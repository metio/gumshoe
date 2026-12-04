;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns gumshoe.detectives.tls-chain
  "Detectives over the TLS chains gumshoe.tls-chain reads: a CA key on
   ECDSA P-256, which Chrome stops trusting on 2027-03-15; a server key on
   P-256, which Chrome asks operators to move off as well; a key exchange
   without a post-quantum group although the client offered X25519MLKEM768;
   certificates that expired, are not valid yet or expire within the
   window; and endpoints whose chain could not be read.

   Chrome announced on 2026-12-03 that from 2027-03-15 it intends to stop
   trusting CA keys using ECDSA P-256 and to show a full-page interstitial
   for every certificate that chains to one, and recommended
   X25519MLKEM768 for the key exchange (\"Keeping HTTPS Connections Safe in
   Chrome\", https://blog.google/security/keeping-https-connections-safe-in-chrome/).

   Every check reads the \"endpoints\" result (or \"key-exchange\") and
   judges only the endpoints that served a chain, so an endpoint that did
   not answer is never judged as clean."
  (:require [gumshoe.reads.result :as result]
            [gumshoe.tls-chain :as tls-chain])
  (:import (java.time Duration Instant LocalDate ZoneOffset)))

(def chrome-p256-distrust
  "The day Chrome intends to stop trusting CA keys on ECDSA P-256."
  (.toInstant (.atStartOfDay (LocalDate/parse "2027-03-15") ZoneOffset/UTC)))

(def default-expiry-days
  "How many days before notAfter a certificate is reported as expiring."
  30)

;; ---------------------------------------------------------------------------
;; reading the evidence

(defn- readings
  "The endpoint readings of the evidence; [] when the endpoints read did
   not answer, which leaves every check unread instead."
  [evidence]
  (let [r (get evidence "endpoints")]
    (if (result/present? r) (vec (:items r)) [])))

(defn- served
  "The readings that served a chain."
  [evidence]
  (filter result/present? (readings evidence)))

(defn- endpoint-of
  [reading]
  (get-in reading [:ref :endpoint]))

(defn p256?
  "Whether a key description (gumshoe.tls) is an EC key on P-256."
  [k]
  (and (= "EC" (:algorithm k)) (= "P-256" (:curve k))))

;; ---------------------------------------------------------------------------
;; CA keys on P-256

(defn p256-ca-keys
  "The CA keys on P-256 a served chain shows, distinct by the CA's name,
   each {:ca <name> :served? <bool> :certified <subject>}: every certificate
   after the leaf, and a CA-flagged or self-issued leaf, whose own key is on
   P-256, and every issuer whose signature on a served certificate was made
   with a 256-bit ECDSA key (gumshoe.tls/issuer-key) - the root, which a
   chain usually leaves out, among them. A served CA certificate wins over
   the same CA known only from a signature."
  [chain]
  (let [own (for [{:keys [position subject key ca? self-issued?]} chain
                  :when (and (p256? key) (or (pos? position) ca? self-issued?))]
              {:ca subject :served? true})
        signed (for [{:keys [subject issuer issuer-key]} chain
                     :when (p256? issuer-key)]
                 {:ca issuer :served? false :certified subject})]
    (vals (reduce (fn [acc {:keys [ca] :as k}]
                    (if (contains? acc ca) acc (assoc acc ca k)))
                  (array-map)
                  (concat own signed)))))

(defn detect-p256-ca-keys
  "A critical finding per CA key on P-256 in each served chain, naming the
   Chrome distrust of 2027-03-15 (past or coming, by :now)."
  [evidence]
  (let [now (or (:now evidence) (Instant/now))
        passed? (not (.isBefore ^Instant now chrome-p256-distrust))]
    (for [reading (served evidence)
          {:keys [ca served? certified]} (p256-ca-keys (:items reading))]
      {:severity :critical
       :component (endpoint-of reading)
       :summary (str (format "CA key on ECDSA P-256: %s" ca)
                     (when-not served? (format " (not served; read from its signature on %s)" certified))
                     (if passed?
                       " - Chrome distrusts chains to such CAs since 2027-03-15"
                       " - Chrome stops trusting chains to such CAs on 2027-03-15"))
       :ca ca
       :served served?
       :hint (str "Chrome shows a full-page interstitial for this site once the distrust takes effect. "
                  "Get a certificate from a CA whose keys are not on P-256 - P-384 or RSA, ideally a CNSA 1.0 "
                  "compliant one - and serve its chain before 2027-03-15.")})))

;; ---------------------------------------------------------------------------
;; server keys on P-256

(defn detect-p256-server-keys
  "An info finding per served leaf whose own key is on P-256 and which is no
   CA. This is not the distrust: Chrome only encourages moving server keys
   off P-256."
  [evidence]
  (for [reading (served evidence)
        :let [{:keys [subject key ca? self-issued?]} (first (:items reading))]
        :when (and (p256? key) (not ca?) (not self-issued?))]
    {:severity :info
     :component (endpoint-of reading)
     :summary (format "server key on ECDSA P-256: %s" subject)
     :hint (str "Chrome encourages moving server keys off P-256 as well; this alone is not the "
                "2027-03-15 distrust, which concerns the CA keys of the chain.")}))

;; ---------------------------------------------------------------------------
;; key exchange

(defn detect-classical-key-exchange
  "A warning per endpoint that agreed on a key exchange without an ML-KEM
   group although the client offered X25519MLKEM768 first, and one per
   endpoint whose group openssl did not report. Readings whose client did
   not offer the group are not in the key-exchange result, so they are
   never judged."
  [evidence]
  (let [r (get evidence "key-exchange")]
    (if-not (result/present? r)
      []
      (for [{:keys [group protocol] :as reading} (:items r)
            :when (not (tls-chain/post-quantum-group? group))]
        {:severity :warning
         :component (endpoint-of reading)
         :summary (if group
                    (format "key exchange is classical only: %s over %s, although X25519MLKEM768 was offered" group (or protocol "TLS"))
                    (format "key-exchange group was not reported (%s) - the exchange could not be judged" (or protocol "TLS")))
         :group group
         :protocol protocol
         :hint (str "Traffic recorded today can be decrypted once a large quantum computer exists. Enable TLS 1.3 "
                    "with X25519MLKEM768, which Chrome offers and recommends"
                    (when (= "TLSv1.2" protocol) "; TLS 1.2 has no post-quantum key exchange")
                    ".")}))))

;; ---------------------------------------------------------------------------
;; validity

(defn- days-between
  [^Instant from ^Instant to]
  (.toDays (Duration/between from to)))

(defn detect-validity
  "Per served certificate: critical when it expired or is not valid yet,
   a warning when it expires within the expiry window (\"options\"
   :expiry-days, default-expiry-days)."
  [evidence]
  (let [now (or (:now evidence) (Instant/now))
        window (or (get-in evidence ["options" :expiry-days]) default-expiry-days)]
    (for [reading (served evidence)
          {:keys [position subject not-before not-after]} (:items reading)
          :let [what (format "certificate %d (%s)" position subject)
                finding (cond
                          (.isBefore ^Instant not-after now)
                          {:severity :critical
                           :summary (format "%s expired %d days ago" what (days-between not-after now))
                           :hint "clients reject the expired certificate - renew it and serve the new chain"}
                          (.isBefore now ^Instant not-before)
                          {:severity :critical
                           :summary (format "%s is not valid before %s" what not-before)
                           :hint "clients reject it until then - check the server's clock and the certificate's notBefore"}
                          (< (days-between now not-after) window)
                          {:severity :warning
                           :summary (format "%s expires in %d days" what (days-between now not-after))
                           :hint "renew before it lapses"})]
          :when finding]
      (assoc finding :component (endpoint-of reading) :not-after not-after))))

;; ---------------------------------------------------------------------------
;; endpoints

(defn detect-unread-endpoints
  "A warning per endpoint whose chain could not be read while another
   endpoint's could, naming the reason. When no endpoint answered, the
   endpoints read is unread and this check with it."
  [evidence]
  (for [reading (readings evidence)
        :when (result/unread? reading)]
    {:severity :warning
     :component (endpoint-of reading)
     :summary (str "TLS chain could not be read: " (:reason reading))
     :hint "none of this endpoint's certificates were judged; check that it listens and speaks TLS, then run the book again"}))

(defn- about
  "Runs a detective only when the evidence holds a TLS read under key: the
   evidence comes from the tls-chain book, and a scan reading the cluster
   would otherwise hand it a resource list under the same key."
  [key detect]
  (fn [evidence]
    (when (= :tls (get-in evidence [key :ref :source]))
      (detect evidence))))

(def detectives
  [{:name "tls-ca-p256"
    :description "No CA key in the served chain, nor its unserved root, is on ECDSA P-256 (Chrome distrust from 2027-03-15)"
    :requires ["endpoints"]
    :detect (about "endpoints" detect-p256-ca-keys)}
   {:name "tls-server-key-p256"
    :description "The server's own key is not on ECDSA P-256 (advisory; Chrome encourages moving off it)"
    :requires ["endpoints"]
    :detect (about "endpoints" detect-p256-server-keys)}
   {:name "tls-key-exchange"
    :description "The server picks a post-quantum key exchange (X25519MLKEM768) when the client offers one"
    :requires ["key-exchange"]
    :detect (about "key-exchange" detect-classical-key-exchange)}
   {:name "tls-validity"
    :description "Every served certificate is valid now and does not expire within the window"
    :requires ["endpoints"]
    :detect (about "endpoints" detect-validity)}
   {:name "tls-endpoints"
    :description "Every endpoint completed a TLS handshake and served a chain"
    :requires ["endpoints"]
    :detect (about "endpoints" detect-unread-endpoints)}])
