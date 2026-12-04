;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns gumshoe.admission-refusals-test
  "Reading which webhook or policy refused a request from kube-apiserver's
   error message, one fixture per format the API server writes, wrapped the
   way the namespace controller quotes a refused delete."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [gumshoe.admission-refusals :as refusals]))

(defn- quoted
  "message as a NamespaceDeletionContentFailure carries one refused delete."
  [message]
  (str "Failed to delete all resource types, 1 remaining: " message))

(def fixtures
  "Each format with the refusal it reads as."
  {:webhook-denial
   [(quoted "admission webhook \"validate.kyverno.svc-fail\" denied the request: resource ResourceQuota/shop/quota was blocked")
    {:refusal :denied :by :webhook :name "validate.kyverno.svc-fail"}]
   :webhook-denial-without-explanation
   [(quoted "admission webhook \"deny.example.com\" denied the request without explanation")
    {:refusal :denied :by :webhook :name "deny.example.com"}]
   :validating-admission-policy-with-binding
   [(quoted (str "limitranges \"Unknown\" is forbidden: ValidatingAdmissionPolicy 'guard-deletes' with binding "
                 "'guard-deletes-binding' denied request: deleting limit ranges is not allowed"))
    {:refusal :denied :by :validating-admission-policy :name "guard-deletes" :binding "guard-deletes-binding"}]
   :validating-admission-policy-without-binding
   [(quoted "resourcequotas \"Unknown\" is forbidden: ValidatingAdmissionPolicy 'customer-guardrails' denied request: Unknown")
    {:refusal :denied :by :validating-admission-policy :name "customer-guardrails"}]
   :admission-policy-with-binding
   [(quoted (str "policy 'add-labels' with binding 'add-labels-binding' denied request: failed to configure "
                 "binding: no params found for policy binding with `Deny` parameterNotFoundAction"))
    {:refusal :denied :by :admission-policy :name "add-labels" :binding "add-labels-binding"}]
   :admission-policy-without-binding
   [(quoted "policy \"add-labels\" denied request: failed to configure policy: params not found")
    {:refusal :denied :by :admission-policy :name "add-labels"}]
   :webhook-unreachable
   [(quoted (str "Internal error occurred: failed calling webhook \"validate.example.com\": failed to call webhook: "
                 "Post \"https://webhook.policy.svc:443/validate?timeout=10s\": dial tcp 10.0.0.1:443: connect: connection refused"))
    {:refusal :unreachable :by :webhook :name "validate.example.com"}]
   :webhook-unreachable-without-details
   [(quoted "Internal error occurred: failed calling webhook \"validate.example.com\"; no further details available")
    {:refusal :unreachable :by :webhook :name "validate.example.com"}]})

(deftest each-format-reads-as-its-refusal
  (doseq [[format [message expected]] fixtures]
    (testing (name format)
      (is (= expected (refusals/refusal message))))))

(deftest a-message-without-an-admission-refusal-reads-as-none
  (doseq [message [nil ""
                   "Failed to delete all resource types, 1 remaining: Timeout: request did not complete within requested timeout"
                   "Failed to delete all resource types, 1 remaining: pods \"x\" is forbidden: User \"u\" cannot delete resource \"pods\""
                   "Failed to delete all resource types, 1 remaining: limitranges \"Unknown\" is forbidden: ValidatingAdmissionPolicy denied request"
                   "the server could not find the requested resource (delete things.example.com)"]]
    (testing (str message)
      (is (nil? (refusals/refusal message))))))

(deftest a-denial-outranks-an-unreachable-webhook-in-an-aggregate
  (let [message (str "Failed to delete all resource types, 2 remaining: ["
                     "Internal error occurred: failed calling webhook \"a.example.com\": connection refused, "
                     "admission webhook \"b.example.com\" denied the request: no]")]
    (is (= {:refusal :denied :by :webhook :name "b.example.com"} (refusals/refusal message)))))

(deftest the-first-denial-in-an-aggregate-is-named
  (let [message (str "Failed to delete all resource types, 2 remaining: ["
                     "configmaps \"Unknown\" is forbidden: ValidatingAdmissionPolicy 'first' denied request: no, "
                     "admission webhook \"second.example.com\" denied the request: no]")]
    (is (= "first" (:name (refusals/refusal message))))))

(deftest a-validating-admission-policy-is-not-read-as-a-bare-policy
  (let [[message] (:validating-admission-policy-with-binding fixtures)]
    (is (= :validating-admission-policy (:by (refusals/refusal message))))))

(deftest names-are-printable-and-bounded
  (let [hostile (refusals/refusal "admission webhook \"evil\u001b[31m.example.com\" denied the request")
        long-name (refusals/refusal (str "ValidatingAdmissionPolicy '" (apply str (repeat 400 "p")) "' denied request: x"))]
    (is (= "evil.example.com" (:name hostile)))
    (is (= refusals/name-limit (count (:name long-name))))))

(deftest an-empty-name-is-left-out
  (is (= {:refusal :denied :by :webhook} (refusals/refusal "admission webhook \"\" denied the request"))))

(deftest describe-names-the-refusing-control
  (is (= "admission webhook \"deny.example.com\""
         (refusals/describe {:by :webhook :name "deny.example.com"})))
  (is (= "ValidatingAdmissionPolicy 'guard' with binding 'guard-binding'"
         (refusals/describe {:by :validating-admission-policy :name "guard" :binding "guard-binding"})))
  (is (= "admission policy 'add-labels'" (refusals/describe {:by :admission-policy :name "add-labels"})))
  (is (str/starts-with? (refusals/describe {:by :webhook}) "an unnamed admission webhook")))
