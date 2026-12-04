;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns gumshoe.tls-chain-detectives-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [gumshoe.detective :as detective]
            [gumshoe.detectives.tls-chain :as tls]
            [gumshoe.reads.result :as result]
            [gumshoe.tls-chain :as tls-chain])
  (:import (java.time Instant)))

(def ^:private now (Instant/parse "2026-12-04T12:00:00Z"))

(def ^:private p256 {:algorithm "EC" :curve "P-256" :curve-oid "1.2.840.10045.3.1.7" :bits 256})
(def ^:private p384 {:algorithm "EC" :curve "P-384" :curve-oid "1.3.132.0.34" :bits 384})
(def ^:private rsa {:algorithm "RSA" :bits 2048})

(defn- inferred [k] (-> k (select-keys [:algorithm :curve :bits]) (assoc :inferred-from :signature)))

(defn- cert
  [position subject issuer key issuer-key & {:as more}]
  (merge {:position position :subject subject :issuer issuer :key key
          :ca? (pos? position) :self-issued? (= subject issuer)
          :not-before (Instant/parse "2026-11-01T00:00:00Z")
          :not-after (Instant/parse "2027-06-01T00:00:00Z")}
         (when issuer-key {:issuer-key (inferred issuer-key)})
         more))

(defn- served
  [endpoint chain & {:as facts}]
  (result/present {:source :tls :read :chain :endpoint endpoint}
                  (merge {:items (vec chain) :protocol "TLSv1.3" :group "X25519MLKEM768" :hybrid-offered? true} facts)))

(defn- evidence
  [& readings]
  {:now now
   "options" {:expiry-days 30}
   "endpoints" (tls-chain/endpoints-evidence (vec readings))
   "key-exchange" (tls-chain/key-exchange-evidence (vec readings))})

(defn- findings
  [name ev]
  (detective/run-detectives (filter #(= name (:name %)) tls/detectives) ev))

;; chains ---------------------------------------------------------------------

(def ^:private p256-intermediate-under-p384-root
  [(cert 0 "CN=www" "CN=Inter P256" p256 p256)
   (cert 1 "CN=Inter P256" "CN=Root P384" p256 p384)])

(def ^:private all-p384
  [(cert 0 "CN=www" "CN=Inter P384" p384 p384)
   (cert 1 "CN=Inter P384" "CN=Root P384" p384 p384)])

(def ^:private rsa-ca
  [(cert 0 "CN=www" "CN=Inter RSA" rsa rsa)
   (cert 1 "CN=Inter RSA" "CN=Root RSA" rsa rsa)])

(def ^:private p256-leaf-under-p384-ca
  [(cert 0 "CN=www" "CN=Inter P384" p256 p384)
   (cert 1 "CN=Inter P384" "CN=Root P384" p384 p384)])

(def ^:private p384-intermediate-under-unserved-p256-root
  [(cert 0 "CN=www" "CN=Inter P384" p384 p384)
   (cert 1 "CN=Inter P384" "CN=Root P256" p384 p256)])

;; tls-ca-p256 ----------------------------------------------------------------

(deftest a-p256-intermediate-is-the-chrome-distrust
  (let [[f & more] (findings "tls-ca-p256" (evidence (served "a:443" p256-intermediate-under-p384-root)))]
    (is (empty? more) "the leaf's issuer and the served intermediate are one CA")
    (is (= :critical (:severity f)))
    (is (= "a:443" (:component f)))
    (is (= "CN=Inter P256" (:ca f)))
    (is (true? (:served f)))
    (is (str/includes? (:summary f) "2027-03-15"))
    (is (str/includes? (:summary f) "Chrome stops trusting"))))

(deftest a-p384-ca-passes
  (is (empty? (findings "tls-ca-p256" (evidence (served "a:443" all-p384))))))

(deftest an-rsa-ca-passes
  (is (empty? (findings "tls-ca-p256" (evidence (served "a:443" rsa-ca))))))

(deftest a-p256-leaf-under-a-p384-ca-is-not-the-distrust
  (let [ev (evidence (served "a:443" p256-leaf-under-p384-ca))]
    (is (empty? (findings "tls-ca-p256" ev)))
    (testing "it is its own advisory finding"
      (let [[f & more] (findings "tls-server-key-p256" ev)]
        (is (empty? more))
        (is (= :info (:severity f)))
        (is (= "server key on ECDSA P-256: CN=www" (:summary f)))))))

(deftest an-unserved-p256-root-is-found-from-the-signature-it-made
  (let [[f & more] (findings "tls-ca-p256" (evidence (served "a:443" p384-intermediate-under-unserved-p256-root)))]
    (is (empty? more))
    (is (= "CN=Root P256" (:ca f)))
    (is (false? (:served f)))
    (is (str/includes? (:summary f) "not served; read from its signature on CN=Inter P384"))))

(deftest a-served-p256-root-is-the-distrust-too
  (let [chain [(cert 0 "CN=www" "CN=Inter P384" p384 p384)
               (cert 1 "CN=Inter P384" "CN=Root P256" p384 p256)
               (cert 2 "CN=Root P256" "CN=Root P256" p256 nil)]]
    (is (= [["CN=Root P256" true]] (map (juxt :ca :served) (findings "tls-ca-p256" (evidence (served "a:443" chain))))))))

(deftest the-finding-says-the-distrust-is-in-force-after-the-date
  (let [ev (assoc (evidence (served "a:443" p256-intermediate-under-p384-root)) :now (Instant/parse "2027-03-15T00:00:00Z"))]
    (is (str/includes? (:summary (first (findings "tls-ca-p256" ev))) "distrusts chains to such CAs since 2027-03-15"))))

(deftest each-endpoint-is-judged-on-its-own-chain
  (let [fs (findings "tls-ca-p256" (evidence (served "a:443" p256-intermediate-under-p384-root)
                                             (served "b:443" all-p384)))]
    (is (= ["a:443"] (map :component fs)))))

(deftest a-ca-flagged-p256-leaf-counts-as-a-ca-key
  (let [chain [(assoc (cert 0 "CN=Self" "CN=Self" p256 nil) :ca? true)]]
    (is (= ["CN=Self"] (map :ca (findings "tls-ca-p256" (evidence (served "a:443" chain))))))
    (is (empty? (findings "tls-server-key-p256" (evidence (served "a:443" chain)))))))

;; tls-server-key-p256 ---------------------------------------------------------

(deftest a-p384-or-rsa-server-key-gives-no-advisory
  (is (empty? (findings "tls-server-key-p256" (evidence (served "a:443" all-p384) (served "b:443" rsa-ca))))))

;; tls-key-exchange -----------------------------------------------------------

(deftest a-classical-group-when-the-hybrid-was-offered-is-a-warning
  (let [[f & more] (findings "tls-key-exchange" (evidence (served "a:443" all-p384 :group "X25519")))]
    (is (empty? more))
    (is (= :warning (:severity f)))
    (is (= "X25519" (:group f)))
    (is (str/includes? (:summary f) "classical only: X25519 over TLSv1.3"))))

(deftest a-tls12-exchange-says-tls12-has-no-post-quantum-exchange
  (let [[f] (findings "tls-key-exchange" (evidence (served "a:443" all-p384 :group "X25519" :protocol "TLSv1.2")))]
    (is (str/includes? (:hint f) "TLS 1.2 has no post-quantum key exchange"))))

(deftest a-hybrid-group-passes
  (is (empty? (findings "tls-key-exchange" (evidence (served "a:443" all-p384 :group "X25519MLKEM768"))))))

(deftest an-unreported-group-is-a-warning-that-says-so
  (is (= ["key-exchange group was not reported (TLSv1.3) - the exchange could not be judged"]
         (map :summary (findings "tls-key-exchange" (evidence (served "a:443" all-p384 :group nil)))))))

(deftest a-classical-group-the-client-was-not-offered-the-hybrid-for-is-not-judged
  (let [ev (evidence (served "a:443" all-p384 :group "X25519" :hybrid-offered? false))
        checked (detective/mark-unread tls/detectives ev)]
    (is (empty? (findings "tls-key-exchange" ev)))
    (is (:unread (first (filter #(= "tls-key-exchange" (:name %)) checked))) "the check reads as unread, never passed")))

;; tls-validity ---------------------------------------------------------------

(deftest validity-is-judged-against-now-and-the-window
  (let [expired (cert 0 "CN=old" "CN=I" p384 p384 :not-after (Instant/parse "2026-12-01T12:00:00Z"))
        early (cert 1 "CN=early" "CN=R" p384 p384 :not-before (Instant/parse "2026-12-10T00:00:00Z"))
        soon (cert 2 "CN=soon" "CN=R" p384 p384 :not-after (Instant/parse "2026-12-20T12:00:00Z"))
        fine (cert 3 "CN=fine" "CN=R" p384 p384)
        fs (findings "tls-validity" (evidence (served "a:443" [expired early soon fine])))]
    (is (= [[:critical "certificate 0 (CN=old) expired 3 days ago"]
            [:critical "certificate 1 (CN=early) is not valid before 2026-12-10T00:00:00Z"]
            [:warning "certificate 2 (CN=soon) expires in 16 days"]]
           (map (juxt :severity :summary) fs)))))

(deftest the-window-comes-from-the-options
  (let [soon (cert 0 "CN=soon" "CN=R" p384 p384 :not-after (Instant/parse "2026-12-20T12:00:00Z"))]
    (is (empty? (findings "tls-validity" (assoc (evidence (served "a:443" [soon])) "options" {:expiry-days 10}))))
    (is (seq (findings "tls-validity" (assoc (evidence (served "a:443" [soon])) "options" {}))) "the default window is 30 days")))

;; tls-endpoints and unread evidence -------------------------------------------

(deftest an-endpoint-that-did-not-answer-is-a-warning-beside-one-that-did
  (let [ev (evidence (served "a:443" all-p384)
                     (result/unread {:source :tls :read :chain :endpoint "b:443"} "could not connect: refused"))
        [f & more] (findings "tls-endpoints" ev)]
    (is (empty? more))
    (is (= ["b:443" :warning "TLS chain could not be read: could not connect: refused"]
           ((juxt :component :severity :summary) f)))
    (is (empty? (findings "tls-ca-p256" ev)) "the unread endpoint is not judged clean or otherwise")))

(deftest when-no-endpoint-answered-every-check-is-unread
  (let [ev (evidence (result/unread {:source :tls :read :chain :endpoint "b:443"} "no answer before the deadline"))
        checked (detective/mark-unread tls/detectives ev)]
    (is (every? :unread checked))
    (is (empty? (detective/run-detectives tls/detectives ev)))))

(deftest a-cluster-read-under-the-same-key-is-not-judged
  (let [ev {:now now "endpoints" {:items [{:metadata {:name "web"}}]} "key-exchange" {:items []}}]
    (is (empty? (detective/run-detectives tls/detectives ev)))))

(deftest every-detective-is-named-and-described
  (is (= ["tls-ca-p256" "tls-server-key-p256" "tls-key-exchange" "tls-validity" "tls-endpoints"]
         (map :name tls/detectives)))
  (is (every? (comp seq :description) tls/detectives))
  (is (every? (comp seq :requires) tls/detectives)))
