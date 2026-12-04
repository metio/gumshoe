;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns gumshoe.prerequisites-driver-test
  "gumshoe.testing.prerequisites/declared runs a change against a
   recording stub and compares what it read with what it declares, so the
   test hands it no list of commands: over a real book, over each part of
   a run that reads (the :select candidates, the :derive phase, the
   judgement after the confirmation, the post-checks), and the negative
   controls that show it names an undeclared type, a command nothing
   answered, and a run that read nothing."
  (:require [babashka.fs :as fs]
            [clojure.string :as str]
            [clojure.test :as test :refer [deftest is testing]]
            [gumshoe.effect :as effect]
            [gumshoe.kubectl :as kubectl]
            [gumshoe.mutation :as mutation]
            [gumshoe.reads :as reads]
            [gumshoe.runbook :as runbook]
            [gumshoe.shell :as shell]
            [gumshoe.testing.prerequisites :as prereqs]
            [gumshoe.testing.refusal :as refusal]))

;; --- fixtures ------------------------------------------------------------------------

(def ^:private deployment
  {:apiVersion "apps/v1" :kind "Deployment"
   :metadata {:name "web" :namespace "apps" :uid "u-web" :generation 3 :resourceVersion "11"}
   :spec {:replicas 2 :strategy {:type "RollingUpdate"}}
   :status {:observedGeneration 3 :replicas 2 :updatedReplicas 2 :availableReplicas 2}})

(def ^:private secret
  {:apiVersion "v1" :kind "Secret"
   :metadata {:name "web-tls" :namespace "apps" :uid "u-tls" :resourceVersion "5"}})

(def ^:private secret-answered
  [[(refusal/kubectl-get {:type "secrets" :namespace "apps" :name "web-tls"}) secret]])

(defn- read-secret
  [{:keys [context]}]
  (reads/namespaced-object context "apps" "secrets" "web-tls"))

(defn- read-settings
  [{:keys [context]}]
  (reads/namespaced-object context "apps" "configmaps" "web-settings"))

(defn- gate
  "A casebook-style change on Deployment apps/web that refuses unless the
   Secret apps/web-tls exists, with the given keys merged over it."
  [spec]
  (merge {:select {:mode :namespaced :label "Deployment" :candidates (constantly ["apps/web"])}
          :confirm {:action "restart the web Deployment" :destructive? false}
          :effect (fn [{:keys [context]}]
                    (effect/plan (effect/kubectl context "--namespace=apps" "rollout" "restart" "deployment/web")))
          :no-verify "a fixture: nothing is applied"
          :reads {:tls read-secret}
          :refusal (fn [{:keys [tls]}]
                     (reads/refusal-unless-present tls {:what "the Secret apps/web-tls"}))
          :prerequisites {:kubectl-can-get ["secrets"]}}
         spec))

(defn- load-book
  [path]
  (binding [runbook/*loading* true]
    (with-redefs [mutation/book identity]
      (load-file path))))

(defn- failures
  [spec scenarios]
  (let [{:keys [holds? failures]} (prereqs/declared spec scenarios)]
    (is (false? holds?))
    failures))

(defn- undeclared-sentence
  [type]
  (format "the change reads %s, but its :prerequisites declare no get permission for it - add it to :kubectl-can-get, or to :kubectl-can-get-if-served for a type only some clusters serve"
          type))

;; --- a real book ------------------------------------------------------------------------

(deftest restart-declares-every-type-it-reads
  (let [book (load-book "runbooks/kubernetes/workloads/restart.clj")
        {:keys [reads]} (prereqs/is-declared book {:target "Deployment apps/web"
                                                   :cluster [[(refusal/kubectl-get {:type "deployments" :namespace "apps" :name "web"})
                                                              deployment]]})]
    (testing "positive control: the candidates of every workload type and the Deployment were read"
      (is (every? reads ["deployments" "statefulsets" "daemonsets"])))
    (testing "negative control: the same run without deployments declared is caught"
      (is (= ["deployments"]
             (prereqs/undeclared (update-in book [:prerequisites :kubectl-can-get] #(remove #{"deployments"} %))
                                 {:target "Deployment apps/web"
                                  :cluster [[(refusal/kubectl-get {:type "deployments" :namespace "apps" :name "web"})
                                             deployment]]}))))))

;; --- each part of the run ---------------------------------------------------------------

(deftest a-declared-gate-holds
  (let [{:keys [holds? reads undeclared unstubbed]} (prereqs/is-declared (gate {}) {:target "apps/web"})]
    (is holds?)
    (is (= #{"secrets"} reads))
    (is (= [] undeclared unstubbed))))

(deftest a-read-in-reads-must-be-declared
  (is (= [(undeclared-sentence "configmaps")]
         (failures (gate {:reads {:tls read-secret :settings read-settings}}) {:target "apps/web"}))))

(deftest a-read-of-the-select-candidates-must-be-declared
  (let [spec (gate {:select {:mode :namespaced :label "Deployment"
                             :candidates (fn [context]
                                           (for [item (:items (kubectl/get-json context "deployments" "--all-namespaces"))]
                                             (str (get-in item [:metadata :namespace]) "/" (get-in item [:metadata :name]))))}})]
    (is (= [(undeclared-sentence "deployments")] (failures spec {:target "apps/web"})))
    (testing "the candidates are listed only when the run includes :select"
      (is (:holds? (prereqs/declared spec {:target "apps/web" :phases [:before :after]}))))))

(deftest a-read-after-the-confirmation-must-be-declared
  (testing "a :precondition reads the ConfigMap, reached only once the Secret exists"
    (let [spec (gate {:precondition (fn [{:keys [context]}]
                                      (some? (kubectl/get-json context "configmaps" "web-settings" "--namespace=apps")))})]
      (testing "against the empty cluster the change refuses on the Secret first, so the read is never made"
        (is (:holds? (prereqs/declared spec {:target "apps/web"}))))
      (is (= [(undeclared-sentence "configmaps")] (failures spec {:target "apps/web" :cluster secret-answered}))))))

(deftest a-read-in-a-post-check-must-be-declared
  (let [spec (gate {:no-verify nil
                    :verify (fn [{:keys [context]}]
                              [{:description "the web pods run"
                                :check (fn [] (some? (kubectl/get-json context "pods" "--namespace=apps" "--selector=app=web")))}])})]
    (is (= [(undeclared-sentence "pods")] (failures spec {:target "apps/web" :cluster secret-answered})))
    (testing "declared, it holds"
      (is (:holds? (prereqs/declared (assoc-in spec [:prerequisites :kubectl-can-get] ["secrets" "pods"])
                                     {:target "apps/web" :cluster secret-answered}))))))

(deftest a-vector-of-scenarios-covers-each-path
  (let [spec (gate {:precondition (fn [{:keys [context]}]
                                    (some? (kubectl/get-json context "configmaps" "web-settings" "--namespace=apps")))
                    :prerequisites {:kubectl-can-get ["secrets" "configmaps"]}})
        {:keys [argvs]} (prereqs/recorded spec [{:target "apps/web"} {:target "apps/web" :cluster secret-answered}])]
    (is (= #{"secrets" "configmaps"} (prereqs/kubectl-reads argvs)))
    (is (:holds? (prereqs/declared spec [{:target "apps/web"} {:target "apps/web" :cluster secret-answered}])))))

(deftest except-leaves-out-a-type-no-declaration-can-name
  (let [spec (gate {:reads {:tls read-secret :settings read-settings}})]
    (is (= ["configmaps"] (prereqs/undeclared spec {:target "apps/web"})))
    (is (= [] (prereqs/undeclared spec {:target "apps/web" :except ["configmaps"]})))
    (is (:holds? (prereqs/declared spec [{:target "apps/web"} {:target "apps/web" :except ["configmaps"]}])))))

(deftest a-type-declared-where-served-counts
  (is (:holds? (prereqs/declared (gate {:prerequisites {:kubectl-can-get-if-served ["secrets"]}}) {:target "apps/web"}))))

(deftest recorded-returns-the-commands-the-run-made
  (let [{:keys [argvs unstubbed]} (prereqs/recorded (gate {}) {:target "apps/web" :context "ctx-1"})]
    (is (seq argvs))
    (is (every? #(= ["kubectl" "--context=ctx-1"] (take 2 %)) argvs))
    (is (= [] unstubbed))))

;; --- negative controls ------------------------------------------------------------------

(deftest a-gate-that-declares-nothing-fails-naming-each-type
  (is (= [(undeclared-sentence "configmaps") (undeclared-sentence "secrets")]
         (failures (gate {:reads {:tls read-secret :settings read-settings} :prerequisites {}}) {:target "apps/web"}))))

(deftest a-run-that-reads-nothing-proves-nothing
  (is (= ["the run made no kubectl get, so it proves nothing about the declared reads - give a scenario the change proceeds in"]
         (failures (gate {:reads nil :refusal (constantly "the change window is closed")})
                   {:target "apps/web" :phases [:before :after]}))))

(deftest a-command-nothing-answers-never-starts-and-fails
  (let [sentinel (str (fs/create-temp-dir) "/ran")
        spec (gate {:reads {:tls read-secret :probe (fn [_] (shell/execute "touch" sentinel))}})
        found (failures spec {:target "apps/web"})]
    (is (= [(str "a real command was attempted and refused: touch " sentinel
                 " - answer it in :cluster, or it would reach a live system")]
           found))
    (is (not (fs/exists? sentinel)))))

(deftest is-declared-reports-a-failure-through-clojure-test
  (let [reported (atom [])]
    (binding [test/report #(swap! reported conj %)]
      (prereqs/is-declared (gate {:prerequisites {}}) {:target "apps/web"}))
    (is (= [:fail] (map :type @reported)))
    (is (str/starts-with? (:message (first @reported))
                          (str "the change reads what it does not declare:\n  " (undeclared-sentence "secrets"))))))
