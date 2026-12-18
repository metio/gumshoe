;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns gumshoe.tls-chain
  "Evidence collection for the TLS chain an endpoint serves: every
   certificate of the chain with its key and signature (gumshoe.tls/chain),
   the negotiated protocol and cipher, and the key-exchange group, read with
   one `openssl s_client -showcerts` per endpoint. openssl prints the group
   the server chose, which no public JDK API reports, and sends the server
   name (SNI) a caller names.

   The client offers X25519MLKEM768 first, then the classical groups, so a
   server that supports the hybrid post-quantum exchange picks it. OpenSSL
   older than 3.5 does not know that group and refuses the offer before it
   connects; the read is then made again with openssl's default groups and
   the reading says the hybrid group was not offered, so no check can blame
   the server for a choice it was never given.

   Each endpoint's reading is a gumshoe.reads.result: :present with the
   chain as :items and the handshake facts beside them, or :unread with the
   reason when nothing answered, the handshake failed or no certificate came
   back. collect-evidence! combines them into the \"endpoints\" result, and
   key-exchange-evidence into the \"key-exchange\" result of the readings
   whose client offered the hybrid group. Parsing is pure; read-endpoint! is
   the only function that runs a program."
  (:require [clojure.string :as str]
            [gumshoe.concurrent :as concurrent]
            [gumshoe.reads.result :as result]
            [gumshoe.shell :as shell]
            [gumshoe.stdout :as stdout]
            [gumshoe.tls :as tls]))

(def hybrid-groups
  "The groups the client offers, the hybrid post-quantum one first, in
   openssl's -groups syntax."
  "X25519MLKEM768:X25519:secp256r1:secp384r1:secp521r1")

(def default-timeout-ms
  "How long one handshake may take. openssl s_client has no connect timeout
   of its own, so a filtered port would otherwise wait out the kernel's SYN
   retries."
  15000)

(defn post-quantum-group?
  "Whether a key-exchange group name is an ML-KEM group, hybrid
   (X25519MLKEM768, SecP256r1MLKEM768, SecP384r1MLKEM1024) or pure."
  [group]
  (boolean (and (string? group) (re-find #"(?i)MLKEM" group))))

;; ---------------------------------------------------------------------------
;; endpoints

(defn- ip-literal?
  [host]
  (boolean (or (re-matches #"\d{1,3}(\.\d{1,3}){3}" host)
               (str/includes? host ":"))))

(defn parse-endpoint
  "\"host\", \"host:port\" or \"[v6]:port\" as {:host :port :servername
   :endpoint}, the port 443 when none is given. :servername is the host,
   and nil for an IP literal, which TLS does not send as a server name.
   nil for a blank text or a port that is not a number from 1 to 65535."
  [text]
  (let [text (str/trim (str text))
        [_ v6 v6-port] (re-matches #"\[([0-9A-Fa-f:.]+)\](?::(\d+))?" text)
        [_ host port] (when-not v6 (re-matches #"([^:\s\[\]]+)(?::(\d+))?" text))
        host (or v6 host)
        port-text (or v6-port port)
        ;; parse-long answers nil for digits that overflow a long, so only
        ;; an absent port falls back to 443.
        port (if port-text (parse-long port-text) 443)]
    (when (and host port (<= 1 port 65535))
      {:host host
       :port port
       :servername (when-not (ip-literal? host) host)
       :endpoint (if v6 (format "[%s]:%d" host port) (format "%s:%d" host port))})))

(defn s-client-argv
  "The openssl s_client command line for an endpoint, as a vector: the host
   is never reparsed by a shell. groups is the -groups list, or nil for
   openssl's default."
  [{:keys [host port servername]} groups]
  (vec (concat ["openssl" "s_client" "-connect" (if (str/includes? host ":")
                                                    (format "[%s]:%d" host port)
                                                    (format "%s:%d" host port))]
               (if servername ["-servername" servername] ["-noservername"])
               ["-showcerts"]
               (when groups ["-groups" groups]))))

;; ---------------------------------------------------------------------------
;; s_client output

(defn chain-section
  "The text of s_client's \"Certificate chain\" section, up to the line
   \"---\" that ends it; nil when the output has none."
  [out]
  (let [lines (str/split-lines (str out))
        after (drop-while #(not= "Certificate chain" (str/trim %)) lines)]
    (when (seq after)
      (str/join "\n" (take-while #(not= "---" (str/trim %)) (rest after))))))

(defn- first-group
  [re text]
  (some-> (re-find re text) second))

(defn key-exchange-group
  "The key-exchange group s_client reports: the TLS 1.3 group it names
   (\"Negotiated TLS1.3 group: X25519MLKEM768\", OpenSSL 3.5 and newer for
   groups without a classical key), else the curve of the peer's ephemeral
   key (\"Peer Temp Key: X25519, 253 bits\", \"Server Temp Key: ECDH,
   prime256v1, 256 bits\" before OpenSSL 3.2). nil when it reports neither."
  [out]
  (let [out (str out)]
    (or (first-group #"(?m)^Negotiated TLS1\.3 group:\s*(\S+)" out)
        (when-let [[_ kind curve] (re-find #"(?m)^(?:Peer|Server) Temp Key:\s*([^,\s]+)(?:,\s*([A-Za-z][^,\s]*))?" out)]
          (if (and (= "ECDH" kind) curve) curve kind)))))

(defn handshake
  "The handshake facts of s_client's output: :connected?, :protocol and
   :cipher (nil when the handshake did not complete, which openssl prints as
   NONE), :group (key-exchange-group) and :verify {:code :message}, openssl's
   own verdict against the local trust store."
  [out]
  (let [out (str out)
        [_ protocol cipher] (re-find #"(?m)^New, (\S+), Cipher is (\S+)" out)
        [_ code message] (re-find #"(?m)^\s*Verify return code:\s*(\d+)\s*\((.*)\)" out)]
    (cond-> {:connected? (boolean (re-find #"(?m)^CONNECTED\(" out))
             :protocol (when-not (= "(NONE)" protocol) protocol)
             :cipher (when-not (= "(NONE)" cipher) cipher)
             :group (key-exchange-group out)}
      code (assoc :verify {:code (parse-long code) :message message}))))

(defn group-refused?
  "Whether openssl refused the -groups list before connecting, as OpenSSL
   older than 3.5 refuses X25519MLKEM768."
  [{:keys [exit out err]}]
  (and (not (zero? (or exit 1)))
       (not (re-find #"(?m)^CONNECTED\(" (str out)))
       (boolean (re-find #"(?i)groups" (str err out)))))

(defn- last-line
  [text]
  (last (remove str/blank? (str/split-lines (str text)))))

(defn reading
  "The reading of one endpoint from one s_client run, {:exit :out :err},
   as a result. hybrid-offered? says whether the client offered
   X25519MLKEM768. :present carries the chain as :items beside :protocol,
   :cipher, :group, :verify and :hybrid-offered?; :unread carries the reason
   when the run timed out, never connected, did not complete the handshake
   or brought back no certificate. A chain whose certificates do not parse
   is :unread too, naming the parser's complaint."
  [{:keys [endpoint host port servername]} hybrid-offered? {:keys [exit out err] :as run}]
  (let [ref (cond-> {:source :tls :read :chain :endpoint endpoint :host host :port port}
              servername (assoc :servername servername))
        facts (handshake out)
        why (fn [reason] (result/unread ref reason (assoc (dissoc facts :verify) :hybrid-offered? hybrid-offered?)))]
    (cond
      (= 124 exit) (why "no answer before the deadline")
      (= 127 exit) (why (str "openssl could not run: " (or (last-line err) "not installed")))
      (not (:connected? facts)) (why (str "could not connect: " (or (last-line err) (last-line out) (str "exit " exit))))
      :else
      (let [parsed (try {:chain (tls/chain (chain-section out))}
                        (catch Exception e {:error (or (ex-message e) (str e))}))]
        (cond
          (:error parsed) (why (str "the served certificates do not parse: " (:error parsed)))
          (nil? (:protocol facts)) (why (str "the TLS handshake failed: " (or (last-line err) "no protocol was negotiated")))
          (empty? (:chain parsed)) (why "the server sent no certificate")
          :else (result/present ref (merge facts {:items (:chain parsed)
                                                  :hybrid-offered? hybrid-offered?})))))))

;; ---------------------------------------------------------------------------
;; reading endpoints

(defn read-endpoint!
  "Reads the chain an endpoint serves (parse-endpoint's map) with openssl
   s_client, offering hybrid-groups, and once more with openssl's default
   groups when this openssl refuses that list. Each run is bounded by
   timeout-ms. Returns the endpoint's reading."
  ([endpoint] (read-endpoint! endpoint default-timeout-ms))
  ([endpoint timeout-ms]
   (let [run (fn [groups]
               (binding [shell/*timeout-ms* timeout-ms]
                 (apply shell/execute-with-stdin "" (s-client-argv endpoint groups))))
         offered (run hybrid-groups)]
     (if (group-refused? offered)
       (reading endpoint false (run nil))
       (reading endpoint true offered)))))

(defn- reasons-of
  [readings]
  (str/join "; " (distinct (keep #(when (:reason %) (str (get-in % [:ref :endpoint]) ": " (:reason %))) readings))))

(defn endpoints-evidence
  "The readings of every endpoint as one result: :present with the readings
   as :items when at least one endpoint served a chain, :unread naming each
   endpoint's reason when none did, and not-asked when no endpoint was
   given."
  [readings]
  (let [ref {:source :tls :read :endpoints :endpoints (mapv #(get-in % [:ref :endpoint]) readings)}]
    (cond
      (empty? readings) (result/not-asked {:source :tls :read :endpoints} "no endpoint was given")
      (every? result/unread? readings) (result/unread ref (str "no endpoint served a chain: " (reasons-of readings))
                                                      {:items (vec readings)})
      :else (result/present ref {:items (vec readings)}))))

(defn key-exchange-evidence
  "The readings whose client offered X25519MLKEM768 and that answered, as
   one result: :present with them as :items, or :unread when there is none,
   saying whether no endpoint answered or this openssl could not offer the
   group. Only these readings say anything about the server's choice."
  [readings]
  (let [ref {:source :tls :read :key-exchange}
        answered (filter result/present? readings)
        offered (filterv :hybrid-offered? answered)]
    (cond
      (empty? readings) (result/not-asked ref "no endpoint was given")
      (seq offered) (result/present ref {:items offered})
      (empty? answered) (result/unread ref "no endpoint served a chain")
      :else (result/unread ref "this openssl cannot offer X25519MLKEM768 (OpenSSL 3.5 or newer can), so the server's choice says nothing"))))

(defn- describe-key
  [{:keys [algorithm curve bits]}]
  (cond
    curve (str algorithm " " curve)
    bits (str algorithm " " bits)
    :else (str algorithm)))

(defn summary-line
  "One line about a reading: the endpoint, protocol, group and each
   certificate's key from the leaf up, or the reason it was not read."
  [reading]
  (if (result/present? reading)
    (format "%s %s %s: %s" (get-in reading [:ref :endpoint]) (or (:protocol reading) "?") (or (:group reading) "?")
            (str/join " <- " (map #(describe-key (:key %)) (:items reading))))
    (format "%s: %s" (get-in reading [:ref :endpoint]) (:reason reading))))

(defn rows
  "One map per endpoint for the machine-readable report: :endpoint, :state,
   and either the handshake facts with the chain as :certificates, or the
   :reason it was not read."
  [endpoints]
  (vec (for [r (:items endpoints)]
         (merge {:endpoint (get-in r [:ref :endpoint])
                 :servername (get-in r [:ref :servername])
                 :state (:state r)}
                (if (result/present? r)
                  (-> (select-keys r [:protocol :cipher :group :hybrid-offered? :verify])
                      (assoc :certificates (:items r)))
                  {:reason (:reason r)})))))

(defmethod result/describe :tls
  [{:keys [read endpoint endpoints]}]
  (case read
    :chain (str "the TLS chain of " endpoint)
    :endpoints (str "the TLS chains of " (if (seq endpoints) (str/join ", " endpoints) "the endpoints"))
    :key-exchange "the key exchange with the endpoints"
    (str "the TLS " (name (or read :chain)) " read")))

(defn collect-evidence!
  "Reads every endpoint text (see parse-endpoint) in parallel, each run
   bounded by :timeout-ms. Returns {:now \"endpoints\" \"key-exchange\"}; a
   text that is no endpoint is an :unread reading naming it."
  [{:keys [endpoints timeout-ms] :or {timeout-ms default-timeout-ms}}]
  (stdout/print-section "🔍 Evidence (openssl s_client)")
  (stdout/item :info (format "reading the TLS chain of %d endpoint%s" (count endpoints) (if (= 1 (count endpoints)) "" "s")))
  (let [readings (concurrent/all
                  (for [text endpoints]
                    (if-let [endpoint (parse-endpoint text)]
                      #(read-endpoint! endpoint timeout-ms)
                      (constantly (result/unread {:source :tls :read :chain :endpoint (str text)}
                                                 "not an endpoint: write host, host:port or [v6]:port")))))]
    (doseq [r readings]
      (stdout/item (if (result/present? r) :info :finding) (summary-line r)))
    {:now (java.time.Instant/now)
     "endpoints" (endpoints-evidence readings)
     "key-exchange" (key-exchange-evidence readings)}))
