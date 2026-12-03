;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns gumshoe.reads-all-gone-test
  "The list form of a confirmed absence: all-absent? and some-present? over
   results, and all-gone?, some-exist?, objects and all-gone-check over a
   list of refs read through a scripted kubectl. A read that did not answer
   satisfies neither polarity."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [gumshoe.reads :as reads]
            [gumshoe.reads.result :as result]
            [gumshoe.shell :as shell]
            [gumshoe.testing.commands :as commands]
            [gumshoe.verify :as verify]))

(def ^:private seed 20261129)

(defn- result-in
  "A result in state for a ref named n."
  [state n]
  (let [ref {:type "secrets" :namespace "shop" :name n}]
    (case state
      :present (result/present ref {:object {:metadata {:name n :namespace "shop"}}})
      :absent (result/absent ref)
      :unread (result/unread ref "the API server did not answer"))))

(defn- results-in
  "One result per state, named after its position."
  [states]
  (map-indexed (fn [i state] (result-in state (str "s" i))) states))

;; --- the pure judgement ----------------------------------------------------------

(deftest all-absent-holds-only-when-every-read-answered-absent
  (doseq [[states all-absent some-present]
          [[[] true false]
           [[:absent] true false]
           [[:absent :absent] true false]
           [[:present] false true]
           [[:absent :present] false true]
           [[:unread] false false]
           [[:absent :unread] false false]
           [[:present :unread] false false]
           [[:unread :unread] false false]]]
    (testing (pr-str states)
      (is (= all-absent (reads/all-absent? (results-in states))))
      (is (= some-present (reads/some-present? (results-in states)))))))

(deftest anything-that-is-not-a-result-counts-as-a-read-that-did-not-answer
  (doseq [v [nil {} {:state :maybe} "absent" (sorted-map :state :absent)]]
    (testing (pr-str v)
      (is (false? (reads/all-absent? [(result-in :absent "a") v])))
      (is (false? (reads/some-present? [(result-in :present "a") v]))))))

(def ^:private gen-states
  (gen/vector (gen/elements [:present :absent :unread]) 0 12))

(defn- polarity-property
  "The property both polarities hold over any list of results: gone? is
   all-absent? exactly when every state is :absent, exists? is some-present?
   exactly when no state is :unread and one is :present, and a list holding
   an :unread result satisfies neither."
  [gone? exists?]
  (prop/for-all [states gen-states]
    (let [rs (results-in states)
          unread? (some #{:unread} states)]
      (and (= (every? #{:absent} states) (gone? rs))
           (= (boolean (and (not unread?) (some #{:present} states))) (exists? rs))
           (or (not unread?) (and (false? (gone? rs)) (false? (exists? rs))))
           (not (and (gone? rs) (exists? rs)))))))

(deftest an-unanswered-read-satisfies-neither-polarity
  (let [r (tc/quick-check 500 (polarity-property reads/all-absent? reads/some-present?) :seed seed)]
    (is (:pass? r) (pr-str (select-keys r [:shrunk :fail])))))

(deftest the-property-catches-a-negation-standing-in-for-either-polarity
  ;; positive controls: each negation holds on silence, so the property must
  ;; find a counterexample
  (is (not (:pass? (tc/quick-check 500 (polarity-property #(not (reads/some-present? %)) reads/some-present?)
                                   :seed seed))))
  (is (not (:pass? (tc/quick-check 500 (polarity-property reads/all-absent? #(not (reads/all-absent? %)))
                                   :seed seed)))))

;; --- collection through a scripted kubectl ----------------------------------------

(defn- ref-named [n] {:type "secrets" :namespace "shop" :name n})

(defn- answer-for
  "What kubectl prints for a named get of n in answer kind."
  [answer n]
  (case answer
    :absent {:exit 0 :out "" :err ""}
    :present {:exit 0 :out (format "{\"kind\":\"Secret\",\"metadata\":{\"name\":\"%s\",\"namespace\":\"shop\"}}" n) :err ""}
    :another {:exit 0 :out "{\"kind\":\"Secret\",\"metadata\":{\"name\":\"other\",\"namespace\":\"shop\"}}" :err ""}
    :garbage {:exit 0 :out "{\"kind\":" :err ""}
    :timeout {:exit 1 :out "" :err "Unable to connect to the server: i/o timeout"}
    :forbidden {:exit 1 :out "" :err "Error from server (Forbidden): secrets is forbidden"}))

(def ^:private answer-state
  {:absent :absent :present :present :another :unread :garbage :unread :timeout :unread :forbidden :unread})

(defn- scripted
  "A runner answering the named get of each ref by the answer at its
   position in answers."
  [answers]
  (commands/answering
   (fn [& argv]
     (let [n (some #(when (re-matches #"n\d+" %) %) argv)]
       (answer-for (get answers n) n)))))

(deftest every-ref-is-read-once-in-the-order-given
  (let [runner (scripted {"n0" :absent "n1" :present "n2" :timeout})
        rs (shell/with-runner runner (reads/objects "ctx" (map ref-named ["n0" "n1" "n2"])))]
    (is (= [:absent :present :unread] (map result/state-of rs)))
    (is (= ["n0" "n1" "n2"] (map (comp :name :ref) rs)))
    (is (= {"n0" 1 "n1" 1 "n2" 1}
           (frequencies (map #(some (fn [a] (when (re-matches #"n\d+" a) a)) %) (commands/commands runner)))))
    (is (every? #(and (some #{"--namespace=shop"} %) (some #{"--ignore-not-found"} %))
                (commands/commands runner)))))

(deftest no-refs-are-gone-and-read-nothing
  (let [runner (scripted {})]
    (is (true? (shell/with-runner runner (reads/all-gone? "ctx" []))))
    (is (false? (shell/with-runner runner (reads/some-exist? "ctx" []))))
    (is (empty? (commands/commands runner)))))

(deftest a-ref-without-a-name-is-refused-before-any-read
  (is (thrown? IllegalArgumentException
               (shell/with-runner (scripted {}) (reads/all-gone? "ctx" [{:type "secrets" :namespace "shop"}])))))

(def ^:private gen-answers
  (gen/vector (gen/elements (keys answer-state)) 0 8))

(def ^:private collection-property
  (prop/for-all [answers gen-answers]
    (let [names (map #(str "n" %) (range (count answers)))
          script (zipmap names answers)
          refs (map ref-named names)
          states (map answer-state answers)
          gone (shell/with-runner (scripted script) (reads/all-gone? "ctx" refs))
          exists (shell/with-runner (scripted script) (reads/some-exist? "ctx" refs))]
      (and (= (every? #{:absent} states) gone)
           (= (boolean (and (not-any? #{:unread} states) (some #{:present} states))) exists)
           (or (not-any? #{:unread} states) (and (false? gone) (false? exists)))))))

(deftest any-kubectl-answer-that-is-not-a-clean-absence-keeps-the-list-from-being-gone
  (let [r (tc/quick-check 200 collection-property :seed seed)]
    (is (:pass? r) (pr-str (select-keys r [:shrunk :fail])))))

;; --- the post-check -------------------------------------------------------------

(deftest the-post-check-fails-closed
  (let [refs (map ref-named ["n0" "n1"])
        check (reads/all-gone-check "ctx" refs)]
    (is (= "all 2 listed object(s) are gone" (:description check)))
    (is (true? (:verifies-absence? check)))
    (is (= [] (verify/fail-closed-findings [check])))
    (testing "it holds once both reads answer absent and not while one exists"
      (is (true? (shell/with-runner (scripted {"n0" :absent "n1" :absent}) ((:check check)))))
      (is (false? (shell/with-runner (scripted {"n0" :absent "n1" :present}) ((:check check))))))
    (testing "positive control: the negation of some-exist? holds on a cluster that does not answer"
      (is (= [{:description "negated" :answer :unanswered} {:description "negated" :answer :mixed}]
             (map #(select-keys % [:description :answer])
                  (verify/fail-closed-findings
                   [{:description "negated" :verifies-absence? true
                     :check #(not (reads/some-exist? "ctx" refs))}])))))))

(deftest the-post-check-takes-a-description
  (is (= "the Ansible leftovers are gone"
         (:description (reads/all-gone-check "ctx" [] "the Ansible leftovers are gone")))))

