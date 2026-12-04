;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns gumshoe.conformance-fail-closed-test
  "gumshoe.conformance judging the post-checks of the specs a casebook names
   with gumshoe.verify/fail-closed-findings, each driven by its scenario."
  (:require [babashka.fs :as fs]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [gumshoe.conformance :as conformance]
            [gumshoe.http :as http]
            [gumshoe.kubectl :as kubectl]
            [gumshoe.loopback-server :as loopback]
            [gumshoe.reads :as reads]
            [gumshoe.verify :as verify]))

(defn- spec-with
  "A complete spec over a namespaced CronJob subject whose :verify returns
   (checks ctx)."
  [checks]
  {:prerequisites {:kubectl-can-patch ["cronjobs"]}
   :select {:mode :namespaced :label "CronJob"}
   :subject {:type "cronjobs"}
   :confirm {:action "suspend a CronJob" :destructive? false}
   :effect (fn [_] [])
   :verify checks})

(def ^:private scenario {:target "shop/nightly"})

(defn- suspended-check
  "A post-check about the subject's state, built on object-holds?: it
   fails closed."
  [{:keys [context ref]}]
  {:description "the CronJob is suspended"
   :check #(verify/object-holds? (kubectl/get-namespaced-resource context (:namespace ref) "cronjobs" (:name ref))
                                 (fn [o] (true? (get-in o [:spec :suspend]))))})

(defn- gone-check
  "A post-check whose success is an absence, confirmed with confirmed-gone?."
  [{:keys [context ref]}]
  {:description "the CronJob is gone"
   :check #(kubectl/confirmed-gone? context (:namespace ref) "cronjobs" (:name ref))})

;; --- the problems in words: pure ----------------------------------------------

(deftest each-fail-closed-rule-reads-as-a-problem
  (is (= "has a post-check \"x\" that holds on a cluster that does not answer"
         (conformance/fail-closed-problem {:description "x" :answer :unanswered})))
  (is (= "has a post-check \"x\" that holds on a cluster that answers that nothing exists, and does not declare :verifies-absence? true"
         (conformance/fail-closed-problem {:description "x" :answer :absent})))
  (is (= "has a post-check \"x\" that holds while the read `kubectl get pods a` goes unanswered, and does not hold once it answers"
         (conformance/fail-closed-problem {:description "x" :answer :mixed :silent ["kubectl" "get" "pods" "a"]}))))

;; --- reaching the post-checks a scenario drives --------------------------------

(deftest the-post-checks-are-those-verify-returns-over-the-derived-context
  (let [seen (atom nil)
        {:keys [checks problem]} (conformance/scenario-post-checks
                                  (spec-with (fn [ctx] (reset! seen ctx) [(suspended-check ctx)]))
                                  scenario)]
    (is (nil? problem))
    (is (= ["the CronJob is suspended"] (map :description checks)))
    (is (= {:type "cronjobs" :namespace "shop" :name "nightly"} (select-keys (:ref @seen) [:type :namespace :name])))
    (is (= "ctx" (:context @seen)) "the connection defaults as gumshoe.testing.plan's does")
    (is (some? (:object @seen)) "by default the subject read answers as a cluster holding it")))

(deftest a-scenario-that-reaches-no-post-check-is-a-problem
  (testing "no :verify"
    (is (= {:problem "has no :verify, so it has no post-check to judge"}
           (conformance/scenario-post-checks (dissoc (spec-with nil) :verify) scenario))))
  (testing "a pick the spec refuses"
    (is (str/starts-with? (:problem (conformance/scenario-post-checks (spec-with (fn [_] [])) {:target "no-namespace"}))
                          "has no post-check for the scenario: its pick was refused")))
  (testing "a :derive read that did not answer, under the scenario's own :answers"
    (is (str/starts-with? (:problem (conformance/scenario-post-checks
                                     (spec-with (fn [_] []))
                                     (assoc scenario :answers (fn [& _] {:exit 1 :err "Unable to connect to the server"}))))
                          "has no post-check for the scenario: a read of its :derive phase did not answer")))
  (testing "a :verify that throws"
    (is (= {:problem "has no post-check for the scenario: its :verify threw: boom"}
           (conformance/scenario-post-checks (spec-with (fn [_] (throw (ex-info "boom" {})))) scenario)))))

;; --- judging them ---------------------------------------------------------------

(deftest post-checks-that-fail-closed-have-no-problem
  (is (= [] (conformance/fail-closed-problems (spec-with (fn [ctx] [(suspended-check ctx)])) scenario)))
  (is (= [] (conformance/fail-closed-problems
             (spec-with (fn [ctx] [(assoc (gone-check ctx) :verifies-absence? true)])) scenario))
      "an absence check that says so holds where nothing exists"))

(deftest an-absence-check-without-its-flag-is-named
  (is (= ["has a post-check \"the CronJob is gone\" that holds on a cluster that answers that nothing exists, and does not declare :verifies-absence? true"]
         (conformance/fail-closed-problems (spec-with (fn [ctx] [(gone-check ctx)])) scenario))))

(deftest a-check-that-holds-on-silence-is-named-with-the-silent-read
  (let [refs [{:type "secrets" :namespace "shop" :name "a"} {:type "secrets" :namespace "shop" :name "b"}]
        problems (conformance/fail-closed-problems
                  (spec-with (fn [{:keys [context]}]
                               [{:description "negated" :verifies-absence? true :check #(not (reads/some-exist? context refs))}]))
                  scenario)]
    (is (= 2 (count problems)) (pr-str problems))
    (is (= "has a post-check \"negated\" that holds on a cluster that does not answer" (first problems)))
    (is (re-find #"^has a post-check \"negated\" that holds while the read `kubectl .*` goes unanswered, and does not hold once it answers$"
                 (second problems)))))

(deftest an-empty-or-malformed-list-of-post-checks-is-a-problem
  (is (= ["returned no post-check for the scenario, so nothing was judged"]
         (conformance/fail-closed-problems (spec-with (fn [_] [])) scenario)))
  (is (= ["has a post-check that is not well-formed: {:timeout 5}"]
         (conformance/fail-closed-problems (spec-with (fn [_] [{:timeout 5 :check (fn [] true)}])) scenario))))

(deftest max-reads-bounds-the-mixed-worlds
  (let [refs (for [n ["a" "b" "c"]] {:type "secrets" :namespace "shop" :name n})
        spec (spec-with (fn [{:keys [context]}] [{:description "negated" :verifies-absence? true :check #(not (reads/some-exist? context refs))}]))]
    (is (= 2 (count (conformance/fail-closed-problems spec scenario {:max-reads 6}))))
    (is (= 1 (count (conformance/fail-closed-problems spec scenario {:max-reads 0})))
        "with no read varied, only the uniform worlds are judged")))

(deftest an-http-read-reaches-no-host
  (let [server (loopback/recording! (fn [_] (loopback/response "200 OK" "{}")))
        check {:description "the endpoint answers 200" :check #(= 200 (:status (http/request :get (:url server) {})))}]
    (try
      (is (= [] (conformance/fail-closed-problems (spec-with (fn [_] [check])) scenario))
          "a request reads as an unreachable host, so the check never holds")
      (is (= [] @(:requests server)) "no request reached the server")
      (testing "positive control: without the guard the same check reaches the server and holds on silence"
        (is (some #(= :unanswered (:answer %)) (verify/fail-closed-findings [check])))
        (is (seq @(:requests server))))
      (finally ((:close server))))))

;; --- the gate, over a casebook that names its specs -----------------------------

(def ^:private header
  (str ";; SPDX-FileCopyrightText: The casebook Authors\n"
       ";; SPDX-License-" "Identifier: Apache-2.0\n\n"))

(def ^:private steps-library
  (str header
       "(ns casebook.failclosed.steps\n"
       "  \"Specs whose post-checks fail closed, and one that does not.\"\n"
       "  (:require [gumshoe.kubectl :as kubectl]\n"
       "            [gumshoe.verify :as verify]))\n\n"
       "(def ^:private base\n"
       "  {:prerequisites {:kubectl-can-patch [\"cronjobs\"]}\n"
       "   :select {:mode :namespaced :label \"CronJob\"}\n"
       "   :subject {:type \"cronjobs\"}\n"
       "   :effect (fn [_] [])})\n\n"
       "(def suspend\n"
       "  (assoc base\n"
       "         :confirm {:action \"suspend a CronJob\" :destructive? false}\n"
       "         :verify (fn [{:keys [context ref]}]\n"
       "                   [{:description \"suspended\"\n"
       "                     :check #(verify/object-holds? (kubectl/get-namespaced-resource context (:namespace ref) \"cronjobs\" (:name ref))\n"
       "                                                   (fn [o] (true? (get-in o [:spec :suspend]))))}])))\n\n"
       "(def remove-job\n"
       "  (assoc base\n"
       "         :confirm {:action \"delete a CronJob\" :destructive? true}\n"
       "         :verify (fn [{:keys [context ref]}]\n"
       "                   [{:description \"gone\"\n"
       "                     :check #(kubectl/confirmed-gone? context (:namespace ref) \"cronjobs\" (:name ref))}])))\n"))

(def ^:private playbook-library
  (str header
       "(ns casebook.failclosed.maintenance\n"
       "  \"A playbook with one step whose absence check lacks its flag.\"\n"
       "  (:require [casebook.failclosed.steps :as steps]))\n\n"
       "(def playbook\n"
       "  {:select {:mode :namespaced :label \"CronJob\"}\n"
       "   :confirm {:action \"maintain a CronJob\" :destructive? true}\n"
       "   :steps [(assoc steps/suspend :title \"Suspend\")\n"
       "           (assoc steps/remove-job :title \"Remove\")]})\n"))

(def ^:private remove-book
  (str header
       "(ns casebook.failclosed.remove\n"
       "  \"Deletes a CronJob through the library's spec.\"\n"
       "  (:require [casebook.failclosed.steps :as steps]\n"
       "            [gumshoe.mutation :as mutation]))\n\n"
       "(mutation/book (merge steps/remove-job {:description \"Deletes a CronJob\"}))\n"))

(defn- casebook!
  [files]
  (let [root (fs/create-temp-dir {:prefix "casebook"})]
    (doseq [[path content] files
            :let [file (fs/path root path)]]
      (fs/create-dirs (fs/parent file))
      (spit (str file) content))
    (str root)))

(defn- roots
  [root]
  {:books [(str (fs/path root "runbooks"))]
   :libraries [(str (fs/path root "libraries"))]})

(defn- fail-closed
  [findings]
  (filterv #(= :fail-closed (:check %)) findings))

(deftest a-casebook-naming-its-specs-gets-the-fail-closed-rules
  (let [root (casebook! {"libraries/casebook/failclosed/steps.clj" steps-library
                         "libraries/casebook/failclosed/maintenance.clj" playbook-library
                         "runbooks/remove.clj" remove-book})
        book (str (fs/path root "runbooks" "remove.clj"))
        absent "that holds on a cluster that answers that nothing exists, and does not declare :verifies-absence? true"]
    (try
      (testing "a casebook that names nothing gets no fail-closed judgement"
        (is (= [] (fail-closed (conformance/findings-in (roots root))))))
      (testing "a spec whose post-check fails closed has no finding"
        (is (= [] (fail-closed (conformance/findings-in
                                (assoc (roots root) :fail-closed [{:spec 'casebook.failclosed.steps/suspend
                                                                   :scenario {:target "shop/nightly"}}]))))))
      (testing "a library spec, a book and a playbook's step are each named"
        (let [findings (fail-closed (conformance/findings-in
                                     (assoc (roots root)
                                            :fail-closed [{:spec 'casebook.failclosed.steps/remove-job :scenario {:target "shop/nightly"}}
                                                          {:book book :scenario {:target "shop/nightly"}}
                                                          {:spec 'casebook.failclosed.maintenance/playbook :scenario {:target "shop/nightly"}}])))
              messages (map :message findings)]
          (is (= 3 (count findings)) (pr-str messages))
          (is (= (str "mutation spec casebook.failclosed.steps/remove-job has a post-check \"gone\" " absent) (first messages)))
          (is (str/ends-with? (:file (first findings)) "casebook/failclosed/steps.clj") "named against the var's file")
          (is (= book (:file (second findings))))
          (is (= (str "mutation spec casebook.failclosed.maintenance/playbook step 2 \"Remove\" has a post-check \"gone\" " absent)
                 (nth messages 2))
              "only the step that breaks a rule")))
      (testing ":only keeps one spec by name, and one it does not hold is a finding naming those it does"
        (is (= [] (fail-closed (conformance/findings-in
                                (assoc (roots root) :fail-closed [{:spec 'casebook.failclosed.maintenance/playbook
                                                                   :only "casebook.failclosed.maintenance/playbook step 1 \"Suspend\""
                                                                   :scenario {:target "shop/nightly"}}])))))
        (let [[finding] (fail-closed (conformance/findings-in
                                      (assoc (roots root) :fail-closed [{:spec 'casebook.failclosed.maintenance/playbook
                                                                         :only "step 3" :scenario {:target "shop/nightly"}}])))]
          (is (str/starts-with? (:message finding) "fail-closed entry names no mutation spec \"step 3\"; it holds \"casebook.failclosed.maintenance/playbook step 1"))))
      (testing "an entry that names nothing to judge is a finding"
        (is (= ["fail-closed entry names casebook.failclosed.steps/missing, which does not resolve to a var"
                "fail-closed entry names neither a :spec nor a :book: {}"]
               (map :message (fail-closed (conformance/findings-in
                                           (assoc (roots root) :fail-closed [{:spec 'casebook.failclosed.steps/missing}
                                                                             {:scenario {:target "a/b"}}])))))))
      (testing "verify! fails naming the spec"
        (let [err (java.io.StringWriter.)
              e (binding [*out* (java.io.StringWriter.) *err* err]
                  (try (conformance/verify! (assoc (roots root) :fail-closed [{:book book :scenario {:target "shop/nightly"}}]))
                       nil
                       (catch clojure.lang.ExceptionInfo e e)))]
          (is (= 1 (:babashka/exit (ex-data e))))
          (is (str/includes? (str err) "has a post-check \"gone\""))
          (is (str/includes? (str err) "(fail-closed)"))))
      (finally (fs/delete-tree root)))))
