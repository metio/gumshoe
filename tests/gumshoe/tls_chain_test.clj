;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns gumshoe.tls-chain-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [gumshoe.der :as der]
            [gumshoe.reads.result :as result]
            [gumshoe.shell :as shell]
            [gumshoe.testing.commands :as commands]
            [gumshoe.tls :as tls]
            [gumshoe.tls-chain :as tls-chain]
            [gumshoe.tls-fixtures :as fx]))

;; One directory of throwaway certificates for the whole namespace:
;;   root-p384 -> inter-p256 -> leaf-a (P-256)
;;   root-p256 -> inter-p384 -> leaf-b (P-384)
;;   root-rsa  -> leaf-c (P-256)
;;   root-ed   -> leaf-d (Ed25519)
;;   root-p521 -> leaf-e (RSA 2048)

(def ^:dynamic *dir* nil)

(use-fixtures :once
  (fn [run]
    (fx/with-dir
      (fn [dir]
        (fx/root! dir "root-p384" [:ec "P-384"])
        (fx/issue! dir "inter-p256" [:ec "P-256"] "root-p384" true)
        (fx/issue! dir "leaf-a" [:ec "P-256"] "inter-p256" false)
        (fx/root! dir "root-p256" [:ec "P-256"])
        (fx/issue! dir "inter-p384" [:ec "P-384"] "root-p256" true)
        (fx/issue! dir "leaf-b" [:ec "P-384"] "inter-p384" false)
        (fx/root! dir "root-rsa" [:rsa 2048])
        (fx/issue! dir "leaf-c" [:ec "P-256"] "root-rsa" false)
        (fx/root! dir "root-ed" [:ed25519])
        (fx/issue! dir "leaf-d" [:ed25519] "root-ed" false)
        (fx/root! dir "root-p521" [:ec "P-521"])
        (fx/issue! dir "leaf-e" [:rsa 2048] "root-p521" false)
        (binding [*dir* dir] (run))))))

(defn- chain-of
  [& names]
  (tls/chain (apply fx/pem *dir* names)))

;; --- DER ---------------------------------------------------------------------

(deftest an-object-identifier-reads-as-its-dotted-string
  (let [bs (byte-array (map unchecked-byte [0x06 0x08 0x2a 0x86 0x48 0xce 0x3d 0x03 0x01 0x07]))]
    (is (= "1.2.840.10045.3.1.7" (der/oid bs (der/element bs 0))))))

(deftest a-long-form-length-is-read
  (let [bs (byte-array (concat (map unchecked-byte [0x04 0x81 0x80]) (repeat 128 (byte 1))))]
    (is (= {:tag 0x04 :start 3 :end 131} (der/element bs 0)))))

(deftest der-that-ends-early-throws
  (let [bs (byte-array (map unchecked-byte [0x30 0x05 0x02 0x01]))]
    (is (thrown? clojure.lang.ExceptionInfo (der/element bs 0)))
    (is (thrown? clojure.lang.ExceptionInfo (der/expect (der/element (byte-array (map unchecked-byte [0x02 0x01 0x00])) 0) :oid)))))

;; --- certificates ------------------------------------------------------------

(deftest each-certificate-names-its-key-algorithm-curve-and-size
  (testing "EC keys carry the curve OID and name"
    (let [[leaf inter] (chain-of "leaf-a" "inter-p256")]
      (is (= {:algorithm "EC" :oid "1.2.840.10045.2.1" :curve-oid "1.2.840.10045.3.1.7" :curve "P-256" :bits 256}
             (:key leaf)))
      (is (= "P-256" (get-in inter [:key :curve])))
      (is (= "P-384" (get-in (first (chain-of "inter-p384")) [:key :curve])))
      (is (= {:curve-oid "1.3.132.0.35" :curve "P-521" :bits 521}
             (select-keys (:key (first (chain-of "root-p521"))) [:curve-oid :curve :bits])))))
  (testing "an RSA key carries its modulus size"
    (is (= {:algorithm "RSA" :oid "1.2.840.113549.1.1.1" :bits 2048} (:key (first (chain-of "leaf-e"))))))
  (testing "an Ed25519 key"
    (is (= {:algorithm "Ed25519" :oid "1.3.101.112" :bits 256} (:key (first (chain-of "leaf-d")))))))

(deftest each-certificate-names-subject-issuer-signature-validity-and-position
  (let [[leaf inter] (chain-of "leaf-a" "inter-p256")]
    (is (= [0 "CN=leaf-a" "CN=inter-p256" false false] ((juxt :position :subject :issuer :ca? :self-issued?) leaf)))
    (is (= [1 "CN=inter-p256" "CN=root-p384" true false] ((juxt :position :subject :issuer :ca? :self-issued?) inter)))
    (is (= "ecdsa-with-SHA256" (get-in leaf [:signature :algorithm])))
    (is (= "1.2.840.10045.4.3.2" (get-in leaf [:signature :oid])))
    (is (instance? java.time.Instant (:not-before leaf)))
    (is (.isBefore ^java.time.Instant (:not-before leaf) (:not-after leaf)))
    (is (re-matches #"[0-9a-f]{64}" (:sha256 leaf)))))

(deftest the-issuer-key-is-read-from-the-signature
  (testing "a P-384 issuer of a P-256 certificate"
    (is (= {:algorithm "EC" :inferred-from :signature :bits 384 :curve "P-384"}
           (:issuer-key (second (chain-of "leaf-a" "inter-p256"))))))
  (testing "a P-256 issuer, which a served chain may leave out as the root"
    (is (= {:algorithm "EC" :inferred-from :signature :bits 256 :curve "P-256"}
           (:issuer-key (first (chain-of "inter-p384")))))
    (is (= "P-256" (get-in (first (chain-of "leaf-a")) [:issuer-key :curve]))))
  (testing "a P-521 issuer"
    (is (= "P-521" (get-in (first (chain-of "leaf-e")) [:issuer-key :curve]))))
  (testing "an RSA issuer's size is the signature's length"
    (is (= {:algorithm "RSA" :inferred-from :signature :bits 2048}
           (:issuer-key (first (chain-of "leaf-c"))))))
  (testing "an Ed25519 issuer"
    (is (= "Ed25519" (get-in (first (chain-of "leaf-d")) [:issuer-key :algorithm]))))
  (testing "a self-issued certificate carries no issuer key apart from its own"
    (let [[root] (chain-of "root-p256")]
      (is (:self-issued? root))
      (is (not (contains? root :issuer-key))))))

(deftest an-unknown-signature-algorithm-infers-nothing
  (is (nil? (tls/issuer-key "1.2.3.4" (byte-array 64))))
  (is (nil? (tls/issuer-key "1.2.840.10045.4.3.2" (byte-array 3))) "an ECDSA value that does not parse"))

(deftest text-without-a-certificate-is-an-empty-chain-and-a-broken-one-throws
  (is (= [] (tls/chain "")))
  (is (= [] (tls/chain "no certificates here")))
  (is (thrown? Exception (tls/chain "-----BEGIN CERTIFICATE-----\nAAAA\n-----END CERTIFICATE-----\n"))))

;; --- endpoints and the command line ------------------------------------------

(deftest an-endpoint-is-host-port-with-443-by-default
  (is (= {:host "example.org" :port 443 :servername "example.org" :endpoint "example.org:443"}
         (tls-chain/parse-endpoint "example.org")))
  (is (= {:host "example.org" :port 8443 :servername "example.org" :endpoint "example.org:8443"}
         (tls-chain/parse-endpoint " example.org:8443 ")))
  (is (= {:host "127.0.0.1" :port 4433 :servername nil :endpoint "127.0.0.1:4433"}
         (tls-chain/parse-endpoint "127.0.0.1:4433")))
  (is (= {:host "::1" :port 443 :servername nil :endpoint "[::1]:443"}
         (tls-chain/parse-endpoint "[::1]")))
  (is (= "[2001:db8::1]:8443" (:endpoint (tls-chain/parse-endpoint "[2001:db8::1]:8443"))))
  (doseq [bad ["" "   " "example.org:0" "example.org:70000" "example.org:99999999999999999999"
               "[::1]:99999999999999999999" "example.org:https" "a b" "http://example.org"]]
    (is (nil? (tls-chain/parse-endpoint bad)) bad)))

(deftest the-command-line-sends-the-server-name-and-the-groups
  (is (= ["openssl" "s_client" "-connect" "example.org:443" "-servername" "example.org" "-showcerts"
          "-groups" tls-chain/hybrid-groups]
         (tls-chain/s-client-argv (tls-chain/parse-endpoint "example.org") tls-chain/hybrid-groups)))
  (is (= ["openssl" "s_client" "-connect" "[::1]:443" "-noservername" "-showcerts"]
         (tls-chain/s-client-argv (tls-chain/parse-endpoint "[::1]") nil)))
  (is (str/starts-with? tls-chain/hybrid-groups "X25519MLKEM768:")))

;; --- s_client output ---------------------------------------------------------

(defn- transcript
  "An s_client -showcerts transcript serving pem, with the key-exchange line
   and protocol given."
  [pem kex-line protocol]
  (str "CONNECTED(00000003)\n---\nCertificate chain\n 0 s:CN=x\n   i:CN=y\n" pem
       "---\nServer certificate\nsubject=CN=x\nissuer=CN=y\n---\nNo client certificate CA names sent\n"
       "Peer signing digest: SHA256\n" kex-line "\n---\nSSL handshake has read 1350 bytes and written 1635 bytes\n"
       "Verification error: self-signed certificate in certificate chain\n---\n"
       "New, " protocol ", Cipher is TLS_AES_256_GCM_SHA384\nProtocol: " protocol "\n"
       "Verify return code: 19 (self-signed certificate in certificate chain)\n---\nDONE\n"))

(deftest the-key-exchange-group-is-read-from-every-openssl-format
  (is (= "X25519MLKEM768" (tls-chain/key-exchange-group "Negotiated TLS1.3 group: X25519MLKEM768\n")))
  (is (= "X25519" (tls-chain/key-exchange-group "Peer Temp Key: X25519, 253 bits\n")))
  (is (= "X25519" (tls-chain/key-exchange-group "Server Temp Key: X25519, 253 bits\n")))
  (is (= "prime256v1" (tls-chain/key-exchange-group "Server Temp Key: ECDH, prime256v1, 256 bits\n")))
  (is (= "DH" (tls-chain/key-exchange-group "Server Temp Key: DH, 2048 bits\n")))
  (is (nil? (tls-chain/key-exchange-group "nothing about keys\n"))))

(deftest post-quantum-groups-are-the-ml-kem-ones
  (is (every? tls-chain/post-quantum-group? ["X25519MLKEM768" "SecP256r1MLKEM768" "SecP384r1MLKEM1024" "MLKEM768"]))
  (is (not-any? tls-chain/post-quantum-group? ["X25519" "secp256r1" "prime256v1" nil])))

(deftest a-transcript-reads-as-handshake-facts-and-a-chain
  (let [endpoint (tls-chain/parse-endpoint "localhost:4433")
        out (transcript (fx/pem *dir* "leaf-a" "inter-p256") "Negotiated TLS1.3 group: X25519MLKEM768" "TLSv1.3")
        r (tls-chain/reading endpoint true {:exit 0 :out out :err ""})]
    (is (result/present? r))
    (is (= {:source :tls :read :chain :endpoint "localhost:4433" :host "localhost" :port 4433 :servername "localhost"} (:ref r)))
    (is (= ["CN=leaf-a" "CN=inter-p256"] (map :subject (:items r))))
    (is (= ["TLSv1.3" "TLS_AES_256_GCM_SHA384" "X25519MLKEM768" true]
           ((juxt :protocol :cipher :group :hybrid-offered?) r)))
    (is (= {:code 19 :message "self-signed certificate in certificate chain"} (:verify r)))
    (is (not (str/includes? (pr-str r) "Master-Key")) "the evidence keeps parsed facts, never the transcript")))

(deftest a-transcript-that-failed-reads-as-unread-with-its-reason
  (let [endpoint (tls-chain/parse-endpoint "localhost:4433")]
    (is (= "no answer before the deadline" (:reason (tls-chain/reading endpoint true {:exit 124 :out "" :err ""}))))
    (is (str/starts-with? (:reason (tls-chain/reading endpoint true {:exit 1 :out "" :err "connect:errno=111\n"}))
                          "could not connect: connect:errno=111"))
    (is (str/starts-with? (:reason (tls-chain/reading endpoint true {:exit 127 :out "" :err "not found"}))
                          "openssl could not run"))
    (is (str/starts-with? (:reason (tls-chain/reading endpoint true
                                                      {:exit 1 :err "40E7:error:0A00010B:SSL routines:wrong version number\n"
                                                       :out "CONNECTED(00000003)\n---\nno peer certificate available\n---\nNew, (NONE), Cipher is (NONE)\n"}))
                          "the TLS handshake failed: "))
    (is (= "the server sent no certificate"
           (:reason (tls-chain/reading endpoint true {:exit 0 :err "" :out (transcript "" "Peer Temp Key: X25519, 253 bits" "TLSv1.3")}))))
    (is (str/starts-with? (:reason (tls-chain/reading endpoint true
                                                      {:exit 0 :err ""
                                                       :out (transcript "-----BEGIN CERTIFICATE-----\nAAAA\n-----END CERTIFICATE-----\n"
                                                                        "Peer Temp Key: X25519, 253 bits" "TLSv1.3")}))
                          "the served certificates do not parse"))
    (is (every? result/unread? [(tls-chain/reading endpoint true {:exit 124 :out "" :err ""})]))))

(deftest openssl-refusing-the-hybrid-group-is-told-apart-from-a-failed-connection
  (is (tls-chain/group-refused? {:exit 1 :out "" :err "Call to SSL_CONF_cmd(-groups, X25519MLKEM768:X25519) failed\n"}))
  (is (not (tls-chain/group-refused? {:exit 1 :out "" :err "connect:errno=111\n"})))
  (is (not (tls-chain/group-refused? {:exit 0 :out "CONNECTED(00000003)\n" :err ""}))))

(deftest a-refused-group-list-is-read-again-without-it
  (let [calls (atom [])
        out (transcript (fx/pem *dir* "leaf-c") "Server Temp Key: X25519, 253 bits" "TLSv1.3")]
    (shell/with-runner
      (commands/answering-input
       (fn [_ & argv]
         (swap! calls conj (vec argv))
         (if (some #{"-groups"} argv)
           {:exit 1 :out "" :err "Call to SSL_CONF_cmd(-groups, X25519MLKEM768) failed\n"}
           {:exit 0 :out out :err ""})))
      (let [r (tls-chain/read-endpoint! (tls-chain/parse-endpoint "localhost:4433") 1000)]
        (is (result/present? r))
        (is (false? (:hybrid-offered? r)))
        (is (= 2 (count @calls)))
        (is (not-any? #{"-groups"} (second @calls)))))))

;; --- combining readings ------------------------------------------------------

(def ^:private ok-offered (result/present {:source :tls :read :chain :endpoint "a:443"} {:items [] :group "X25519" :hybrid-offered? true}))
(def ^:private ok-not-offered (result/present {:source :tls :read :chain :endpoint "b:443"} {:items [] :group "X25519" :hybrid-offered? false}))
(def ^:private failed (result/unread {:source :tls :read :chain :endpoint "c:443"} "could not connect"))

(deftest the-endpoints-result-is-unread-only-when-no-endpoint-answered
  (is (result/present? (tls-chain/endpoints-evidence [failed ok-offered])))
  (is (= 2 (count (:items (tls-chain/endpoints-evidence [failed ok-offered])))))
  (let [r (tls-chain/endpoints-evidence [failed])]
    (is (result/unread? r))
    (is (str/includes? (:reason r) "c:443: could not connect")))
  (is (result/not-asked? (tls-chain/endpoints-evidence []))))

(deftest the-key-exchange-result-holds-only-readings-that-offered-the-hybrid-group
  (is (= [ok-offered] (:items (tls-chain/key-exchange-evidence [ok-offered ok-not-offered failed]))))
  (let [r (tls-chain/key-exchange-evidence [ok-not-offered failed])]
    (is (result/unread? r))
    (is (str/includes? (:reason r) "cannot offer X25519MLKEM768")))
  (is (= "no endpoint served a chain" (:reason (tls-chain/key-exchange-evidence [failed]))))
  (is (result/not-asked? (tls-chain/key-exchange-evidence []))))

(deftest a-reading-is-described-for-an-operator
  (is (= "the TLS chain of a:443" (result/describe (:ref ok-offered))))
  (is (= "the TLS chains of a:443, c:443" (result/describe {:source :tls :read :endpoints :endpoints ["a:443" "c:443"]}))))

(deftest the-report-rows-carry-each-endpoints-chain-or-reason
  (is (= [{:endpoint "a:443" :servername nil :state :present :group "X25519" :hybrid-offered? true :certificates []}
          {:endpoint "c:443" :servername nil :state :unread :reason "could not connect"}]
         (tls-chain/rows (tls-chain/endpoints-evidence [ok-offered failed]))))
  (is (= [] (tls-chain/rows (tls-chain/endpoints-evidence [])))))
