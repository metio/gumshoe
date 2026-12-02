;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns gumshoe.verify-quantified-test
  "A post-check may declare the set it judges, :over with :each. Over
   members it holds when :each holds for every one; over no member it
   proves nothing, so a run reports it as nothing to verify and never as
   verified."
  (:require [briko.text :as text]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [gumshoe.outcome :as outcome]
            [gumshoe.reads.result :as result]
            [gumshoe.shell :as shell]
            [gumshoe.testing.commands :as commands]
            [gumshoe.verify :as verify]))

(defn- judged
  "Runs f on a clock that advances without sleeping, with a fresh run
   record and output captured. Returns what f returned, the record, what
   was printed and the milliseconds the clock advanced."
  [f]
  (let [clock (atom 0)
        record (outcome/fresh)
        out (java.io.StringWriter.)
        value (binding [*out* out *err* out
                        outcome/*record* record
                        verify/*clock* {:now (fn [] @clock) :sleep (fn [ms] (swap! clock + (long ms)))}]
                (f))]
    {:value value :record @record :out (text/strip-escapes (str out)) :waited @clock}))

;; --- the shape -----------------------------------------------------------------------

(deftest a-quantified-check-holds-when-each-holds-for-every-member
  (is (true? ((verify/check-of {:description "d" :over [1 2 3] :each pos?}))))
  (is (false? ((verify/check-of {:description "d" :over [1 -2 3] :each pos?}))))
  (is (true? ((verify/check-of {:description "d" :over (fn [] [1]) :each pos?})))
      "a function :over is called for its members"))

(deftest a-quantified-check-over-nothing-is-vacuous
  (doseq [members [[] () #{} nil (constantly []) (constantly nil)]]
    (testing (pr-str members)
      (is (= verify/vacuous ((verify/check-of {:description "d" :over members :each (constantly false)}))))
      (is (= :vacuous (verify/attempt (verify/check-of {:description "d" :over members :each (constantly true)})))))))

(deftest a-check-without-over-keeps-its-check
  (let [f (constantly true)]
    (is (identical? f (verify/check-of {:description "d" :check f})))))

(deftest well-formed-checks
  (doseq [[label c =>] [["a :check" {:description "d" :check (constantly true)} true]
                        ["an :over collection" {:description "d" :over [1] :each pos?} true]
                        ["an :over function" {:description "d" :over (constantly [1]) :each pos?} true]
                        ["an :over nil" {:description "d" :over nil :each pos?} true]
                        ["both :check and :over" {:description "d" :check (constantly true) :over [1] :each pos?} false]
                        ["an :over without :each" {:description "d" :over [1]} false]
                        ["an :each keyword" {:description "d" :over [{:a 1}] :each :a} true]
                        ["an :each that cannot be called" {:description "d" :over [1] :each true} false]
                        ["an :over that is a number" {:description "d" :over 3 :each pos?} false]
                        ["no description" {:over [1] :each pos?} false]
                        ["neither" {:description "d"} false]]]
    (testing label
      (is (= => (verify/well-formed? c))))))

;; --- a run -----------------------------------------------------------------------------

(deftest a-check-over-an-empty-collection-reports-nothing-to-verify-at-once
  (let [{:keys [value record out waited]}
        (judged #(verify/eventually {:description "the planned routes are Accepted" :over [] :each (constantly true)}))]
    (is (true? value) "the run goes on, as after a best-effort check")
    (is (zero? waited) "a collection cannot fill, so nothing is waited for")
    (is (= ["nothing to verify: the planned routes are Accepted"] (:unconfirmed record)))
    (is (str/includes? out "nothing to verify: the planned routes are Accepted - the set it checks is empty") out)
    (is (not (str/includes? out "verified: the planned routes")) out)))

(deftest a-check-over-a-set-read-again-waits-for-members
  (testing "members that appear while it waits are judged"
    (let [reads (atom 0)
          {:keys [value record]}
          (judged #(verify/eventually {:description "d" :timeout 60 :interval 5
                                       :over (fn [] (if (< (swap! reads inc) 3) [] [:a :b])) :each some?}))]
      (is (true? value))
      (is (= 3 @reads))
      (is (nil? (:unconfirmed record)))))
  (testing "a set that stays empty for the whole window is nothing to verify"
    (let [reads (atom 0)
          {:keys [value record waited]}
          (judged #(verify/eventually {:description "d" :timeout 20 :interval 5
                                       :over (fn [] (swap! reads inc) []) :each some?}))]
      (is (true? value))
      (is (= 20000 waited))
      (is (= 5 @reads))
      (is (= ["nothing to verify: d"] (:unconfirmed record))))))

(deftest a-member-that-does-not-hold-fails-the-check
  (let [{:keys [value record out]}
        (judged #(verify/all [{:description "every route is Accepted" :timeout 10 :interval 5
                               :over [{:accepted true} {:accepted false}] :each :accepted}]))]
    (is (false? value))
    (is (false? (:verified record)))
    (is (= ["every route is Accepted"] (:unverified record)))
    (is (str/includes? out "NOT verified within 10s: every route is Accepted") out)))

(deftest a-read-of-the-set-that-does-not-answer-is-not-verified
  (let [{:keys [value out record]}
        (judged #(verify/eventually {:description "d" :timeout 10 :interval 5
                                     :over (fn [] (throw (result/unread-exception "the API server did not answer")))
                                     :each some?}))]
    (is (false? value))
    (is (nil? (:unconfirmed record)) "an unanswered read is not an empty set")
    (is (str/includes? out "the last read did not answer: the API server did not answer") out)))

(deftest a-check-marked-to-fail-on-an-empty-set-waits-out-its-window-and-fails
  (let [{:keys [value record out waited]}
        (judged #(verify/eventually {:description "d" :timeout 10 :interval 5 :over [] :each some?
                                     ::verify/empty :fails}))]
    (is (false? value))
    (is (= 10000 waited))
    (is (nil? (:unconfirmed record)))
    (is (str/includes? out "NOT verified within 10s: d - the set it checks is empty") out)))

(deftest all-records-a-vacuous-check-as-unconfirmed-and-the-banner-says-so
  (let [{:keys [value record]}
        (judged #(do (outcome/applied!)
                     (verify/all [{:description "the release is Ready" :check (constantly true)}
                                  {:description "every planned rename landed" :over [] :each some?}])))]
    (is (true? value))
    (is (true? (:verified record)))
    (is (= ["nothing to verify: every planned rename landed"] (:unconfirmed record)))
    (is (= {:tone :neutral
            :text "DONE - applied, NOT confirmed (best effort): nothing to verify: every planned rename landed"}
           (outcome/banner {:changes? true :outcome :ok} record)))))

(deftest a-malformed-quantified-check-is-refused
  (let [{:keys [value out]} (judged #(verify/eventually {:description "d" :over [1] :check (constantly true) :each some?}))]
    (is (false? value))
    (is (str/includes? out "refusing a malformed post-check") out)))

(deftest fail-closed-findings-never-hold-a-check-over-an-empty-set
  (is (= [] (verify/fail-closed-findings
             [{:description "every pod is Ready"
               :over (fn [] (:items (shell/execute "kubectl" "get" "pods" "-o" "json")))
               :each (constantly true)}])))
  (testing "control: a check that holds on nothing is named"
    (is (= [{:description "d" :answer :unanswered} {:description "d" :answer :absent}]
           (verify/fail-closed-findings [{:description "d" :check (constantly true)}])))))
