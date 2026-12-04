;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns gumshoe.derived-checklist-test
  "gumshoe.testing.prerequisites/derived runs a change spec's read phases
   once against a scripted cluster, records every command they start,
   computes its plan, and derives the kubectl checklist its code implies:
   get on every type a read named, and the verbs of its effects on their
   types. Joined with the declaration, it is the declaration row for row
   when that names everything, and undeclared-reads over it is empty."
  (:require [briko.json :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [gumshoe.effect :as effect]
            [gumshoe.kubectl :as kubectl]
            [gumshoe.shell :as shell]
            [gumshoe.testing.commands :as commands]
            [gumshoe.testing.prerequisites :as prereqs]))

(defn- answer
  "A cluster holding the namespace shop, its secrets a and b, its
   Deployment web and a ConfigMap marker; a read of any other type answers
   an empty list."
  [& argv]
  (let [args (set argv)
        items (cond
                (args "namespaces") [{:metadata {:name "shop"}}]
                (args "secrets") [{:metadata {:namespace "shop" :name "a"}} {:metadata {:namespace "shop" :name "b"}}]
                (args "configmaps") [{:metadata {:namespace "shop" :name "marker"}}]
                :else [])]
    {:exit 0 :out (json/write-string {:items items}) :err ""}))

(defn- names
  [context namespace type]
  (kubectl/names-of (kubectl/get-namespaced context namespace type)))

(def ^:private spec
  {:description "Rotates the secrets of a namespace"
   :select {:mode :one :label "Namespace"
            :candidates (fn [context] (kubectl/names-of (kubectl/get-json context "namespaces")))}
   :confirm {:action "rotate the secrets of a namespace" :destructive? true}
   :no-guard "a test"
   :prerequisites {:installed-tools ["kubectl"]
                   :kubectl-can-get ["namespaces" "secrets" "configmaps"]
                   :kubectl-can-patch ["deployments"]}
   :touches {:delete [{:type "secrets" :name "a"} {:type "secrets" :name "b"}]}
   :reads {:secrets (fn [{:keys [context target]}] (names context target "secrets"))}
   :effect (fn [{:keys [context target secrets]}]
             (apply effect/plan
                    (concat (for [s secrets] (effect/kubectl context "-n" target "delete" "secrets" s))
                            [(effect/kubectl context "-n" target "rollout" "restart" "deployments/web")])))
   :verify (fn [{:keys [context target]}]
             [{:description "the marker is still there"
               :check (fn [] (contains? (set (names context target "configmaps")) "marker"))}])})

(defn- derive-with
  ([s] (derive-with s {:target "shop"}))
  ([s scenarios] (derive-with s scenarios answer))
  ([s scenarios answering]
   (shell/with-runner (commands/answering answering)
     (prereqs/derived s scenarios))))

(deftest a-declaration-naming-everything-is-the-derived-checklist-row-for-row
  (let [{:keys [checklist declared from-reads from-plan missing underived exceptions problem]} (derive-with spec)]
    (is (nil? problem))
    (is (= {:installed-tools ["kubectl"]
            :kubectl-can-get ["namespaces" "secrets" "configmaps"]
            :kubectl-can-patch ["deployments"]
            :kubectl-can-delete ["secrets"]}
           declared)
        "the declaration is the spec's checklist, its :touches included")
    (is (= declared checklist))
    (is (= {:kubectl-can-get ["namespaces" "secrets" "configmaps"]} from-reads)
        "the candidates, the :reads and the post-check each read a type")
    (is (= {:kubectl-can-delete ["secrets"] :kubectl-can-patch ["deployments"]} from-plan))
    (is (= [] missing))
    (is (= [] underived))
    (is (= {:installed-tools ["kubectl"]} exceptions)
        "every kubectl row the spec declares is one its code implies")))

(deftest the-checklist-a-spec-implies-needs-no-kubectl-declaration
  (let [bare (assoc spec :prerequisites {:installed-tools ["kubectl"]} :touches nil)
        {:keys [checklist missing]} (derive-with bare)]
    (is (= {:installed-tools ["kubectl"]
            :kubectl-can-get ["namespaces" "secrets" "configmaps"]
            :kubectl-can-delete ["secrets"]
            :kubectl-can-patch ["deployments"]}
           checklist))
    (is (= [{:key :kubectl-can-get :type "namespaces"} {:key :kubectl-can-get :type "secrets"}
            {:key :kubectl-can-get :type "configmaps"} {:key :kubectl-can-patch :type "deployments"}
            {:key :kubectl-can-delete :type "secrets"}]
           missing)
        "the rows a declaration leaves out are named, in checklist order")
    (is (= checklist (shell/with-runner (commands/answering answer) (prereqs/checklist bare {:target "shop"})))
        "checklist is the one call returning those rows")))

(deftest undeclared-reads-over-the-derived-checklist-is-empty-by-construction
  (let [bare (assoc spec :prerequisites {} :touches nil)
        {:keys [checklist commands]} (derive-with bare)]
    (testing "positive control: the run read the types the declaration left out"
      (is (= ["configmaps" "namespaces" "secrets"] (prereqs/undeclared-reads {} commands))))
    (is (= [] (prereqs/undeclared-reads checklist commands)))))

(deftest a-spec-that-grows-a-read-grows-its-checklist
  (let [grown (assoc-in spec [:reads :ingresses] (fn [{:keys [context target]}] (names context target "ingresses")))
        {:keys [checklist missing]} (derive-with grown)]
    (is (= ["namespaces" "secrets" "configmaps" "ingresses"] (:kubectl-can-get checklist)))
    (is (= [{:key :kubectl-can-get :type "ingresses"}] missing))))

(deftest a-role-that-may-patch-but-not-get-is-caught
  (let [patch-only (assoc spec :prerequisites {:kubectl-can-get ["namespaces" "configmaps"]
                                               :kubectl-can-patch ["deployments"]})
        {:keys [missing]} (derive-with patch-only)]
    (is (= [{:key :kubectl-can-get :type "secrets"}] missing))))

(deftest an-effect-it-cannot-tell-stays-with-the-hand-declaration
  (let [manifest "kind: ConfigMap\nmetadata:\n  name: generated\n"
        applying (assoc spec :effect (fn [{:keys [context target]}]
                                       (effect/kubectl-stdin context manifest "-n" target "apply" "-f" "-")))
        {:keys [underived exceptions from-plan]} (derive-with (assoc applying :prerequisites
                                                                     {:kubectl-can-get ["namespaces" "secrets" "configmaps"]
                                                                      :kubectl-can-patch ["configmaps"]
                                                                      :kubectl-can-create ["configmaps"]}
                                                                     :touches nil))]
    (is (= [(effect/kubectl-stdin "ctx" manifest "-n" "shop" "apply" "-f" "-")] underived))
    (is (= {} from-plan))
    (is (= {:kubectl-can-patch ["configmaps"] :kubectl-can-create ["configmaps"]} exceptions)
        "what the manifest needs is what the declaration must still name")))

(deftest a-type-declared-only-where-served-is-not-made-unconditional
  (let [served (assoc spec :prerequisites {:kubectl-can-get ["namespaces" "configmaps"]
                                           :kubectl-can-get-if-served ["secrets"]
                                           :kubectl-can-patch ["deployments"]})
        {:keys [checklist missing exceptions]} (derive-with served)]
    (is (= ["namespaces" "configmaps"] (:kubectl-can-get checklist)))
    (is (= [] missing))
    (is (= ["secrets"] (:kubectl-can-get-if-served exceptions)))))

(deftest a-run-that-cannot-be-derived-says-why
  (testing "a read of the :derive phase that did not answer"
    (let [{:keys [problem commands checklist]}
          (derive-with spec {:target "shop"} (fn [& argv]
                              (if (some #{"secrets"} argv)
                                {:exit 1 :out "" :err "Unable to connect to the server: i/o timeout"}
                                (apply answer argv))))]
      (is (str/includes? problem "a read of the :derive phase did not answer"))
      (is (nil? checklist))
      (is (some #(some #{"secrets"} %) commands) "the commands that ran are still returned")))
  (testing "an effect that reads the cluster"
    (let [{:keys [problem]} (derive-with (assoc spec :effect (fn [{:keys [context target]}]
                                                               (names context target "pods")
                                                               (effect/note "x"))))]
      (is (str/includes? problem "its :effect reached outside the process"))))
  (testing "an effect that returns something that is not a plan"
    (let [{:keys [problem]} (derive-with (assoc spec :effect (constantly {:not "a plan"})))]
      (is (str/includes? problem "not a plan"))))
  (testing "checklist throws naming the problem"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"cannot derive the checklist: .*did not answer"
                          (shell/with-runner (commands/answering (fn [& _] {:exit 1 :out "" :err "timeout"}))
                            (prereqs/checklist spec {:target "shop"}))))))

(def ^:private restarting
  "spec, restarting the Deployment only when --restart is given."
  (assoc spec :effect (fn [{:keys [context target secrets opts]}]
                        (apply effect/plan
                               (concat (for [s secrets] (effect/kubectl context "-n" target "delete" "secrets" s))
                                       (when (:restart opts)
                                         [(effect/kubectl context "-n" target "rollout" "restart" "deployments/web")]))))))

(deftest several-scenarios-derive-every-path-they-take
  (let [bare (assoc restarting :prerequisites {} :touches nil)]
    (is (= {:kubectl-can-delete ["secrets"]} (:from-plan (derive-with bare [{:target "shop"}])))
        "one scenario derives only its own path")
    (let [{:keys [from-plan checklist plan]} (derive-with bare [{:target "shop"} {:target "shop" :opts {:restart true}}])]
      (is (= {:kubectl-can-delete ["secrets"] :kubectl-can-patch ["deployments"]} from-plan))
      (is (= ["deployments"] (:kubectl-can-patch checklist)))
      (is (= 5 (count plan)) "both plans, in scenario order"))
    (testing "a declared row only another path needs is an exception until a scenario takes that path"
      (is (= {:installed-tools ["kubectl"] :kubectl-can-patch ["deployments"]}
             (:exceptions (derive-with restarting {:target "shop"}))))
      (is (= {} (:exceptions (derive-with (assoc restarting :prerequisites (dissoc (:prerequisites restarting) :installed-tools))
                                          [{:target "shop"} {:target "shop" :opts {:restart true}}])))))))

(deftest a-scenario-that-cannot-be-derived-is-named-by-its-index
  (let [{:keys [problem]} (derive-with spec [{:target "shop"} {:target "elsewhere" :opts {}}]
                                       (fn [& argv]
                                         (if (some #(str/includes? (str %) "elsewhere") argv)
                                           {:exit 1 :out "" :err "Unable to connect to the server"}
                                           (apply answer argv))))]
    (is (some? problem))
    (is (str/starts-with? problem "scenario 1: ") problem)))

(deftest a-failing-post-check-still-records-its-reads
  (let [{:keys [from-reads problem]}
        (derive-with spec {:target "shop"} (fn [& argv]
                            (if (some #{"configmaps"} argv)
                              {:exit 0 :out (json/write-string {:items []}) :err ""}
                              (apply answer argv))))]
    (is (nil? problem))
    (is (some #{"configmaps"} (:kubectl-can-get from-reads)))))
