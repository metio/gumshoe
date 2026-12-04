;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns gumshoe.fail-closed-sweep-test
  "gumshoe.testing.refusal/fail-closed over real specs, and the negative
   controls that show it fails a gate that proceeds while one of its reads
   does not answer, one that never refuses, one that is skipped as done,
   one that throws, one that reads nothing, and one whose read would make
   a real call."
  (:require [babashka.fs :as fs]
            [clojure.string :as str]
            [clojure.test :as test :refer [deftest is testing]]
            [gumshoe.effect :as effect]
            [gumshoe.mutation :as mutation]
            [gumshoe.reads :as reads]
            [gumshoe.runbook :as runbook]
            [gumshoe.shell :as shell]
            [gumshoe.steps.nodes :as nodes]
            [gumshoe.testing.refusal :as refusal]))

;; --- fixtures ------------------------------------------------------------------------

(def ^:private secret
  {:apiVersion "v1" :kind "Secret"
   :metadata {:name "web-tls" :namespace "apps" :uid "u-tls" :resourceVersion "5"}})

(def ^:private secret-command
  ["kubectl" "--context=fail-closed-control" "--request-timeout=30s" "get" "--namespace=apps"
   "secrets" "web-tls" "--ignore-not-found" "--output=json"])

(def ^:private settings-command
  ["kubectl" "--context=fail-closed-control" "--request-timeout=30s" "get" "--namespace=apps"
   "configmaps" "web-settings" "--ignore-not-found" "--output=json"])

(def ^:private secret-said (str/join " " secret-command))

(def ^:private settings-said (str/join " " settings-command))

(defn- gate
  "A casebook-style change on Deployment apps/web with the given keys."
  [spec]
  (merge {:select {:mode :namespaced :label "Deployment" :candidates (constantly ["apps/web"])}
          :confirm {:action "restart the web Deployment" :destructive? false}
          :effect (fn [{:keys [context]}]
                    (effect/plan (effect/kubectl context "--namespace=apps" "rollout" "restart" "deployment/web")))
          :no-verify "a fixture: nothing is applied"}
         spec))

(defn- read-secret
  [{:keys [context]}]
  (reads/namespaced-object context "apps" "secrets" "web-tls"))

(defn- read-settings
  [{:keys [context]}]
  (reads/namespaced-object context "apps" "configmaps" "web-settings"))

(def ^:private tls-gate
  (gate {:reads {:tls read-secret}
         :refusal (fn [{:keys [tls]}]
                    (reads/refusal-unless-present tls {:what "the Secret apps/web-tls"}))}))

(defn- load-book
  [path]
  (binding [runbook/*loading* true]
    (with-redefs [mutation/book identity]
      (load-file path))))

(defn- failures
  [spec scenario]
  (let [{:keys [holds? failures]} (refusal/fail-closed spec scenario)]
    (is (false? holds?))
    failures))

(defn- sweep-sentence
  [read-said tail]
  (format "while %s does not answer, the change must still refuse, as it does against a cluster answering that nothing exists, %s"
          read-said tail))

;; --- real specs -------------------------------------------------------------------------

(deftest cordon-fails-closed-on-every-read
  (let [{:keys [silences sweeps baseline]} (refusal/is-fail-closed nodes/cordon {:target "node-1"})]
    (testing "positive control: the node read was found and swept"
      (is (some #(= ["get" "nodes" "node-1"] (take 3 (drop 3 (:command %)))) silences))
      (is (= (count silences) (count sweeps))))
    (testing "the baseline refused in both judgements"
      (is (= #{:refused} (set (map :verdict (vals baseline))))))))

(deftest restart-fails-closed-on-every-read
  (refusal/is-fail-closed (load-book "runbooks/kubernetes/workloads/restart.clj")
                          {:target "Deployment apps/web"}))

(deftest a-reads-gate-fails-closed-on-every-read
  (let [{:keys [holds? silences sweeps]} (refusal/is-fail-closed tls-gate {:target "apps/web"})]
    (is holds?)
    (testing "the read list is the one the change made, with nothing named by hand"
      (is (= [secret-command] (distinct (map :command silences)))))
    (testing "each silenced read was judged, and every judgement refused"
      (is (every? (fn [sweep] (every? #(= :refused (:verdict (val %))) (dissoc sweep :silence))) sweeps)))
    (testing "the silenced read answered unanswered in each sweep that named it"
      (is (every? (fn [sweep] (some #(seq (get-in (val %) [:calls :silenced])) (dissoc sweep :silence))) sweeps)))))

(deftest a-gate-with-two-reads-fails-closed-on-each
  (let [{:keys [holds? silences]}
        (refusal/is-fail-closed (gate {:reads {:tls read-secret :settings read-settings}
                                       :refusal (fn [{:keys [tls settings]}]
                                                  (or (reads/refusal-unless-present tls {:what "the Secret apps/web-tls"})
                                                      (reads/unread-refusal settings {:what "the ConfigMap apps/web-settings"})))})
                                {:target "apps/web"})]
    (is holds?)
    (is (= #{secret-command settings-command} (set (map :command silences))))))

(deftest a-scenario-cluster-takes-precedence-over-the-empty-one
  (testing "the Secret exists, the ConfigMap does not, and the change refuses on the ConfigMap"
    (let [spec (gate {:reads {:tls read-secret :settings read-settings}
                      :refusal (fn [{:keys [tls settings]}]
                                 (or (reads/refusal-unless-present tls {:what "the Secret apps/web-tls"})
                                     (reads/refusal-unless-present settings {:what "the ConfigMap apps/web-settings"})))})
          {:keys [holds? baseline]}
          (refusal/is-fail-closed spec {:target "apps/web"
                                        :cluster [[(refusal/kubectl-get {:type "secrets" :namespace "apps" :name "web-tls"}) secret]]})]
      (is holds?)
      (is (= "the ConfigMap apps/web-settings does not exist" (get-in baseline [:before :reason]))))))

(deftest the-before-judgement-alone-can-be-swept
  (let [{:keys [baseline sweeps]} (refusal/is-fail-closed tls-gate {:target "apps/web" :phases [:before]})]
    (is (= [:before] (keys baseline)))
    (is (every? #(= #{:before :silence} (set (keys %))) sweeps))))

;; --- negative controls ------------------------------------------------------------------

(deftest a-gate-that-proceeds-on-a-silent-read-fails
  (testing "(absent? r) is false for a read that did not answer, so the refusal lets the change through"
    (let [found (failures (gate {:reads {:tls read-secret}
                                 :refusal (fn [{:keys [tls]}] (when (reads/absent? tls) "the Secret is missing"))})
                          {:target "apps/web"})]
      (is (= (sweep-sentence secret-said "but before the confirmation it proceeded") (first found)))
      (is (= (sweep-sentence secret-said "but after the confirmation it proceeded") (second found)))
      (testing "a single call of a read made twice in one judgement is swept alone"
        (is (some #(str/starts-with? % (str "while the 2nd call of " secret-said " (its other calls answering) does not answer"))
                  found))))))

(deftest only-the-read-that-fails-open-is-named
  (let [found (failures (gate {:reads {:tls read-secret :settings read-settings}
                               :refusal (fn [{:keys [tls settings]}]
                                          (or (reads/refusal-unless-present tls {:what "the Secret apps/web-tls"})
                                              (when (reads/absent? settings) "the ConfigMap is missing")))})
                        {:target "apps/web"
                         :cluster [[(refusal/kubectl-get {:type "secrets" :namespace "apps" :name "web-tls"}) secret]]})]
    (is (seq found))
    (is (every? #(str/includes? % settings-said) found))
    (is (not-any? #(str/includes? % secret-said) found))
    (is (str/includes? (first found) "as it does against the scenario's cluster, which answers that nothing else exists"))))

(deftest a-gate-that-never-refuses-fails-on-the-baseline
  (let [{:keys [holds? failures silences sweeps]} (refusal/fail-closed (gate {:reads {:tls read-secret}}) {:target "apps/web"})]
    (is (false? holds?))
    (is (= ["against a cluster answering that nothing exists, the change must refuse, but before the confirmation it proceeded - fail-closed sweeps only a change that refuses there"
            "against a cluster answering that nothing exists, the change must refuse, but after the confirmation it proceeded - fail-closed sweeps only a change that refuses there"]
           failures))
    (testing "nothing is swept over a baseline that did not refuse"
      (is (= [] silences sweeps)))))

(deftest a-gate-skipped-as-done-on-a-silent-read-fails
  (testing "a :done that takes a read that did not answer for the work being done"
    (let [found (failures (gate {:reads {:tls read-secret}
                                 :done (fn [{:keys [tls]}] (reads/unread? tls))
                                 :refusal (fn [{:keys [tls]}]
                                            (reads/refusal-unless-present tls {:what "the Secret apps/web-tls"}))})
                          {:target "apps/web"})]
      (is (some #(= (sweep-sentence secret-said "but before the confirmation it skipped the change as already done") %)
                found)))))

(deftest a-gate-that-throws-on-a-silent-read-fails
  (let [found (failures (gate {:reads {:tls read-secret}
                               :refusal (fn [{:keys [tls]}]
                                          (if (reads/absent? tls) "the Secret is missing" (throw (ex-info "boom" {}))))})
                        {:target "apps/web"})]
    (is (= (sweep-sentence secret-said "but before the confirmation it threw: boom") (first found)))))

(deftest a-gate-that-reads-nothing-proves-nothing
  (is (= ["the change made no read the stubbed cluster answered, so no read could stop answering and the sweep proves nothing"]
         (failures (gate {:refusal (constantly "the change window is closed")}) {:target "apps/web"}))))

(deftest a-command-nothing-answers-never-starts-and-fails
  (let [sentinel (str (fs/create-temp-dir) "/ran")
        spec (gate {:reads {:tls read-secret
                            :probe (fn [_] (shell/execute "touch" sentinel))}
                    :refusal (fn [{:keys [tls]}]
                               (reads/refusal-unless-present tls {:what "the Secret apps/web-tls"}))})
        found (failures spec {:target "apps/web"})]
    (is (= (str "a real command was attempted and refused: touch " sentinel
                " - answer it in :cluster, or it would reach a live system")
           (first found)))
    (is (not (fs/exists? sentinel)))
    (testing "answering it in :cluster lets the sweep judge the gate"
      (is (:holds? (refusal/fail-closed spec {:target "apps/web"
                                              :cluster [[(refusal/argv-starting ["touch"]) ""]]}))))))

(deftest is-fail-closed-reports-a-failure-through-clojure-test
  (let [reported (atom [])]
    (binding [test/report #(swap! reported conj %)]
      (refusal/is-fail-closed (gate {:reads {:tls read-secret}}) {:target "apps/web"}))
    (is (= [:fail] (map :type @reported)))
    (is (str/starts-with? (:message (first @reported)) "the change does not fail closed:\n  against a cluster"))))

;; --- pure parts -------------------------------------------------------------------------

(deftest silences-name-every-command-and-each-repeated-call-per-judgement
  (let [a ["kubectl" "get" "a"]
        b ["kubectl" "get" "b"]
        c ["ssh" "host"]]
    (is (= [{:command a}
            {:command a :phase :after :nth 1}
            {:command a :phase :after :nth 2}
            {:command b}]
           (refusal/silences (array-map :before {:calls {:all [a b] :unstubbed []}}
                                        :after {:calls {:all [a b a c] :unstubbed [c]}}))))
    (testing "a command nothing answered is not silenced"
      (is (= [] (refusal/silences {:before {:calls {:all [c] :unstubbed [c]}}}))))))

(deftest a-silence-names-its-call-with-an-ordinal
  (is (= "kubectl get a" (refusal/describe-silence {:command ["kubectl" "get" "a"]})))
  (is (= ["1st" "2nd" "3rd" "4th" "11th" "12th" "13th" "21st" "22nd" "23rd" "101st" "111th"]
         (for [n [1 2 3 4 11 12 13 21 22 23 101 111]]
           (second (re-find #"^the (\S+) call" (refusal/describe-silence {:command ["x"] :nth n}))))))
  (is (= "the 2nd call of kubectl get a (its other calls answering)"
         (refusal/describe-silence {:command ["kubectl" "get" "a"] :phase :after :nth 2}))))
