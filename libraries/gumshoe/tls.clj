;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns gumshoe.tls
  "Reads X.509 certificates as data. The leaf certificate of a PEM bundle is
   the first one, so that is the one certificate judges; chain reads every
   certificate of the bundle in order, with its key and signature described.

   A key is described from its SubjectPublicKeyInfo, read as DER: the
   algorithm, the named curve of an EC key (OID and name) and the size in
   bits. The key of a certificate's issuer is read from the certificate's
   own signature, which the issuer made: an RSA signature is as long as the
   issuer's modulus, and the two integers of an ECDSA signature are below
   the order of the issuer's curve. A served chain usually leaves out the
   root, so this is how the root's key is known at all. The size alone
   names the curve only among the curves the CA/Browser Forum's Baseline
   Requirements admit for a public CA (P-256, P-384, P-521), and the
   description says it was inferred."
  (:require [clojure.string :as str]
            [gumshoe.der :as der])
  (:import (java.io ByteArrayInputStream)
           (java.security MessageDigest)
           (java.security.cert CertificateFactory X509Certificate)
           (java.util Base64)))

(defn certificate
  "The first certificate in PEM text, as {:subject :not-before :not-after
   :dns-names}, or nil when the text holds none that parses."
  [pem]
  (try
    (let [^X509Certificate cert (.generateCertificate (CertificateFactory/getInstance "X.509")
                                                      (ByteArrayInputStream. (.getBytes (str pem) "US-ASCII")))]
      {:subject (str (.getSubjectX500Principal cert))
       :not-before (.toInstant (.getNotBefore cert))
       :not-after (.toInstant (.getNotAfter cert))
       :dns-names (vec (for [[kind value] (.getSubjectAlternativeNames cert)
                             :when (= 2 kind)]
                         value))})
    (catch Exception _ nil)))

(defn certificate-base64
  "The first certificate of a base64-encoded PEM bundle, as a Secret's
   tls.crt holds it."
  [encoded]
  (try
    (certificate (String. (.decode (Base64/getMimeDecoder) (str/trim (str encoded))) "US-ASCII"))
    (catch Exception _ nil)))

;; ---------------------------------------------------------------------------
;; keys

(def key-algorithms
  "Public key algorithms by the OID of a SubjectPublicKeyInfo."
  {"1.2.840.10045.2.1" "EC"
   "1.2.840.113549.1.1.1" "RSA"
   "1.2.840.113549.1.1.10" "RSA-PSS"
   "1.3.101.112" "Ed25519"
   "1.3.101.113" "Ed448"
   "2.16.840.1.101.3.4.3.17" "ML-DSA-44"
   "2.16.840.1.101.3.4.3.18" "ML-DSA-65"
   "2.16.840.1.101.3.4.3.19" "ML-DSA-87"})

(def curves
  "Named EC curves by OID, with the size of their order in bits."
  {"1.2.840.10045.3.1.7" {:curve "P-256" :bits 256}
   "1.3.132.0.34" {:curve "P-384" :bits 384}
   "1.3.132.0.35" {:curve "P-521" :bits 521}
   "1.3.132.0.10" {:curve "secp256k1" :bits 256}
   "1.3.36.3.3.2.8.1.1.7" {:curve "brainpoolP256r1" :bits 256}
   "1.3.36.3.3.2.8.1.1.11" {:curve "brainpoolP384r1" :bits 384}
   "1.3.36.3.3.2.8.1.1.13" {:curve "brainpoolP512r1" :bits 512}})

(def ^:private fixed-bits
  {"Ed25519" 256 "Ed448" 456})

(defn public-key
  "A SubjectPublicKeyInfo (DER bytes) described as {:algorithm :oid}, with
   :curve-oid, :curve and :bits for an EC key, :bits for an RSA key and an
   Edwards key. :algorithm is the OID itself for an algorithm key-algorithms
   does not name, and :curve is absent for a curve curves does not name.
   Throws on bytes that are no SubjectPublicKeyInfo."
  [^bytes spki]
  (let [[algorithm-id bits] (der/children spki (der/expect (der/element spki 0) :sequence))
        [algorithm-oid parameters] (der/children spki (der/expect algorithm-id :sequence))
        oid (der/oid spki algorithm-oid)
        algorithm (get key-algorithms oid oid)]
    (cond
      (= "EC" algorithm)
      (let [curve-oid (der/oid spki parameters)]
        (merge {:algorithm algorithm :oid oid :curve-oid curve-oid} (get curves curve-oid)))

      (#{"RSA" "RSA-PSS"} algorithm)
      (let [key-bytes (der/bit-string spki bits)
            [modulus] (der/children key-bytes (der/expect (der/element key-bytes 0) :sequence))]
        {:algorithm algorithm :oid oid :bits (.bitLength (der/integer key-bytes modulus))})

      :else
      (cond-> {:algorithm algorithm :oid oid}
        (fixed-bits algorithm) (assoc :bits (fixed-bits algorithm))))))

;; ---------------------------------------------------------------------------
;; signatures

(def signature-algorithms
  "Signature algorithms by OID, each with the family of the key that makes
   them."
  {"1.2.840.10045.4.1" {:name "ecdsa-with-SHA1" :key "EC"}
   "1.2.840.10045.4.3.2" {:name "ecdsa-with-SHA256" :key "EC"}
   "1.2.840.10045.4.3.3" {:name "ecdsa-with-SHA384" :key "EC"}
   "1.2.840.10045.4.3.4" {:name "ecdsa-with-SHA512" :key "EC"}
   "1.2.840.113549.1.1.5" {:name "sha1WithRSAEncryption" :key "RSA"}
   "1.2.840.113549.1.1.11" {:name "sha256WithRSAEncryption" :key "RSA"}
   "1.2.840.113549.1.1.12" {:name "sha384WithRSAEncryption" :key "RSA"}
   "1.2.840.113549.1.1.13" {:name "sha512WithRSAEncryption" :key "RSA"}
   "1.2.840.113549.1.1.10" {:name "RSASSA-PSS" :key "RSA"}
   "1.3.101.112" {:name "Ed25519" :key "Ed25519"}
   "1.3.101.113" {:name "Ed448" :key "Ed448"}
   "2.16.840.1.101.3.4.3.17" {:name "ML-DSA-44" :key "ML-DSA-44"}
   "2.16.840.1.101.3.4.3.18" {:name "ML-DSA-65" :key "ML-DSA-65"}
   "2.16.840.1.101.3.4.3.19" {:name "ML-DSA-87" :key "ML-DSA-87"}})

(def ^:private baseline-curves
  "The curves the Baseline Requirements admit for a public CA's key, by the
   size of their order, smallest first."
  [[256 "P-256"] [384 "P-384"] [521 "P-521"]])

(defn ecdsa-order-bits
  "The size in bits of the larger of the two integers of an ECDSA signature
   value (DER bytes). Both are below the order of the signer's curve, and
   both fall short of its size by more than a few bits only with negligible
   probability."
  [^bytes signature]
  (let [[r s] (der/children signature (der/expect (der/element signature 0) :sequence))]
    (max (.bitLength (der/integer signature r)) (.bitLength (der/integer signature s)))))

(defn issuer-key
  "The issuer's key as far as a signature tells it: {:algorithm
   :inferred-from :signature} with :bits, and :curve for an ECDSA signature
   whose size fits a Baseline Requirements curve. nil for a signature
   algorithm signature-algorithms does not name, or a signature value that
   does not parse."
  [signature-oid ^bytes signature]
  (when-let [{family :key} (get signature-algorithms signature-oid)]
    (try
      (case family
        "EC" (let [bits (ecdsa-order-bits signature)
                   [size curve] (first (filter #(<= bits (first %)) baseline-curves))]
               (cond-> {:algorithm "EC" :inferred-from :signature}
                 size (assoc :bits size :curve curve)))
        "RSA" {:algorithm "RSA" :inferred-from :signature :bits (* 8 (alength signature))}
        (cond-> {:algorithm family :inferred-from :signature}
          (fixed-bits family) (assoc :bits (fixed-bits family))))
      (catch Exception _ nil))))

;; ---------------------------------------------------------------------------
;; chains

(defn- hex
  [^bytes bs]
  (apply str (map #(format "%02x" (bit-and 0xff %)) bs)))

(defn- describe
  [position ^X509Certificate cert]
  (let [subject (str (.getSubjectX500Principal cert))
        issuer (str (.getIssuerX500Principal cert))
        signature-oid (.getSigAlgOID cert)
        self-issued? (= subject issuer)]
    (cond-> {:position position
             :subject subject
             :issuer issuer
             :self-issued? self-issued?
             :ca? (not= -1 (.getBasicConstraints cert))
             :serial (.toString (.getSerialNumber cert) 16)
             :sha256 (hex (.digest (MessageDigest/getInstance "SHA-256") (.getEncoded cert)))
             :not-before (.toInstant (.getNotBefore cert))
             :not-after (.toInstant (.getNotAfter cert))
             :key (try (public-key (.getEncoded (.getPublicKey cert)))
                       (catch Exception e {:algorithm (.getAlgorithm (.getPublicKey cert))
                                           :unparsed (ex-message e)}))
             :signature {:oid signature-oid
                         :algorithm (or (:name (get signature-algorithms signature-oid))
                                        (.getSigAlgName cert))}}
      (not self-issued?) (assoc :issuer-key (issuer-key signature-oid (.getSignature cert))))))

(defn chain
  "Every certificate in PEM text, in the order the text holds them (a served
   chain: the leaf first), each as {:position :subject :issuer :self-issued?
   :ca? :serial :sha256 :not-before :not-after :key :signature} and, unless
   it names itself as its issuer, :issuer-key (see issuer-key). An empty
   vector when the text holds no certificate; throws when one does not
   parse."
  [pem]
  (if (str/includes? (str pem) "-----BEGIN CERTIFICATE-----")
    (vec (map-indexed describe
                      (.generateCertificates (CertificateFactory/getInstance "X.509")
                                             (ByteArrayInputStream. (.getBytes (str pem) "US-ASCII")))))
    []))
