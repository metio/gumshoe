;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns gumshoe.served-prerequisites-test
  ":kubectl-can-get-if-served, :kubectl-can-patch-if-served and
   :kubectl-can-delete-if-served ask about a type only some clusters serve
   and pass where discovery confirms the type is not served, and
   gumshoe.testing.prerequisites compares the kubectl reads a run performed
   with the get permissions a book declares."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [gumshoe.kubectl :as kubectl]
            [gumshoe.prerequisites :as prerequisites]
            [gumshoe.runbook :as runbook]
            [gumshoe.shell :as shell]
            [gumshoe.testing.commands :as commands]
            [gumshoe.testing.prerequisites :as prereqs]))

(def ^:private crd "resourcesets.fluxcd.controlplane.io")

(defn- answering
  "A shell answering `auth can-i` with can-i? and the discovery of the
   fluxcd.controlplane.io group with group, recording every argv in seen."
  [seen can-i? group]
  (fn [& argv]
    (let [argv (vec argv)]
      (swap! seen conj argv)
      (cond
        (some #{"can-i"} argv) {:exit (if can-i? 0 1) :out "" :err ""}
        (some #{"/apis/fluxcd.controlplane.io"} argv) group
        :else {:exit 1 :out "" :err "unexpected"}))))

(def ^:private group-not-found
  {:exit 1 :out "" :err "Error from server (NotFound): the server could not find the requested resource"})

(def ^:private group-unanswered
  {:exit 1 :out "" :err "Unable to connect to the server: dial tcp 192.0.2.1:6443: i/o timeout"})

(defn- checked
  "The label and verdict of the one item :kubectl-can-get-if-served builds
   for crd, checked on kube context ctx against shell, and the argvs it ran."
  [can-i? group]
  (let [seen (atom [])]
    (shell/with-runner (commands/answering (answering seen can-i? group))
      (with-redefs [kubectl/resource-kind (constantly nil)
                    kubectl/current-context (constantly "ctx")]
        (let [items (vec (#'runbook/prerequisite-items {:kubectl-can-get-if-served [crd]} {}))
              [[heading thunk]] items
              result (thunk)]
          (is (= 1 (count items)))
          (is (not-any? #(str/includes? (first %) "unknown prerequisite") items)
              ":kubectl-can-get-if-served is a built-in key")
          {:heading heading :result result :argvs @seen})))))

(deftest a-granted-get-passes-without-asking-discovery
  (let [{:keys [heading result argvs]} (checked true group-not-found)]
    (is (= (str "Kubernetes: can GET " crd " where served") heading))
    (is (= {:ok? true :label (str "Kubernetes: can GET " crd)} result))
    (is (= [["kubectl" "auth" "can-i" "get" crd "--all-namespaces" "--quiet"]] argvs))))

(deftest a-denied-get-of-a-type-the-cluster-does-not-serve-passes
  (let [{:keys [result argvs]} (checked false group-not-found)]
    (is (= {:ok? true :label (str "Kubernetes: " crd " not served - nothing to GET")} result))
    (is (some #(some #{"/apis/fluxcd.controlplane.io"} %) argvs) "discovery decided it")))

(deftest a-denied-get-of-a-served-type-fails
  (let [served {:exit 0 :out "{\"versions\":[{\"version\":\"v1\"}]}" :err ""}
        seen (atom [])]
    (shell/with-runner (commands/answering (fn [& argv]
                                             (let [argv (vec argv)]
                                               (swap! seen conj argv)
                                               (cond
                                                 (some #{"can-i"} argv) {:exit 1 :out "" :err ""}
                                                 (some #{"/apis/fluxcd.controlplane.io"} argv) served
                                                 (some #{"/apis/fluxcd.controlplane.io/v1"} argv)
                                                 {:exit 0 :out "{\"resources\":[{\"name\":\"resourcesets\",\"kind\":\"ResourceSet\"}]}" :err ""}
                                                 :else {:exit 1 :out "" :err "unexpected"}))))
      (with-redefs [kubectl/resource-kind (constantly nil)
                    kubectl/current-context (constantly "ctx")]
        (let [[[_ thunk]] (#'runbook/prerequisite-items {:kubectl-can-get-if-served [crd]} {})]
          (is (= {:ok? false :label (str "Kubernetes: cannot GET " crd)} (thunk))))))))

(deftest a-denied-get-whose-discovery-does-not-answer-fails
  (is (= {:ok? false :label (str "Kubernetes: cannot GET " crd)}
         (:result (checked false group-unanswered)))
      "an unanswered discovery is no confirmation that the type is absent"))

(deftest the-summary-and-the-permission-checks-name-it
  (is (some #{(str "kubectl get, where the cluster serves it: " crd)}
            (prerequisites/summary {:kubectl-can-get-if-served [crd]})))
  (is (= [["get" "secrets"] ["get" crd]]
         (runbook/permission-checks {:kubectl-can-get ["secrets"] :kubectl-can-get-if-served [crd]}))))

;; --- patch and delete where served --------------------------------------------------

(def ^:private served-group
  {:exit 0 :out "{\"versions\":[{\"version\":\"v1\"}]}" :err ""})

(def ^:private served-version
  {:exit 0 :out "{\"resources\":[{\"name\":\"resourcesets\",\"kind\":\"ResourceSet\"}]}" :err ""})

(def ^:private unserved-version
  {:exit 0 :out "{\"resources\":[{\"name\":\"resourcesetinputproviders\",\"kind\":\"ResourceSetInputProvider\"}]}" :err ""})

(defn- cluster
  "A shell answering `auth can-i` with granted?, the discovery of the
   fluxcd.controlplane.io group with group and of its v1 version with
   version, and refusing anything else, recording every argv in seen."
  [seen granted? group version]
  (fn [& argv]
    (let [argv (vec argv)]
      (swap! seen conj argv)
      (cond
        (some #{"can-i"} argv) {:exit (if granted? 0 1) :out "" :err ""}
        (some #{"/apis/fluxcd.controlplane.io"} argv) group
        (some #{"/apis/fluxcd.controlplane.io/v1"} argv) version
        :else {:exit 1 :out "" :err "unexpected"}))))

(defn- verdict
  "The heading, result and argvs of the one item key builds for resource,
   checked on kube context ctx against a cluster built by cluster."
  [key resource granted? group version]
  (let [seen (atom [])]
    (shell/with-runner (commands/answering (cluster seen granted? group version))
      (with-redefs [kubectl/resource-kind (constantly nil)
                    kubectl/current-context (constantly "ctx")]
        (let [items (vec (#'runbook/prerequisite-items {key [resource]} {}))
              [[heading thunk]] items]
          (is (= 1 (count items)) (str key " builds one item"))
          (is (not-any? #(str/includes? (first %) "unknown prerequisite") items)
              (str key " is a built-in key"))
          {:heading heading :result (thunk) :argvs @seen})))))

(deftest patch-and-delete-where-served-follow-the-get-rule
  (doseq [[key verb] [[:kubectl-can-patch-if-served "patch"] [:kubectl-can-delete-if-served "delete"]]
          :let [label (str/upper-case verb)]]
    (testing (str key " granted: passes without asking discovery")
      (let [{:keys [heading result argvs]} (verdict key crd true group-not-found nil)]
        (is (= (str "Kubernetes: can " label " " crd " where served") heading))
        (is (= {:ok? true :label (str "Kubernetes: can " label " " crd)} result))
        (is (= [["kubectl" "auth" "can-i" verb crd "--all-namespaces" "--quiet"]] argvs))))
    (testing (str key " denied on a cluster without the CRD: passes")
      (is (= {:ok? true :label (str "Kubernetes: " crd " not served - nothing to " label)}
             (:result (verdict key crd false group-not-found nil)))))
    (testing (str key " denied where the group is served but this type is not: passes")
      (is (= {:ok? true :label (str "Kubernetes: " crd " not served - nothing to " label)}
             (:result (verdict key crd false served-group unserved-version)))))
    (testing (str key " denied on a cluster serving the CRD: fails")
      (is (= {:ok? false :label (str "Kubernetes: cannot " label " " crd)}
             (:result (verdict key crd false served-group served-version)))))
    (testing (str key " denied while discovery does not answer: fails")
      (is (= {:ok? false :label (str "Kubernetes: cannot " label " " crd)}
             (:result (verdict key crd false group-unanswered nil))))
      (is (= {:ok? false :label (str "Kubernetes: cannot " label " " crd)}
             (:result (verdict key crd false served-group group-unanswered)))
          "a version list that did not answer may be the one serving the type"))))

(deftest a-subresource-is-asked-as-written-and-discovered-by-its-resource
  (let [resource (str crd "/status")
        {:keys [result argvs]} (verdict :kubectl-can-patch-if-served resource false group-not-found nil)]
    (is (= {:ok? true :label (str "Kubernetes: " crd " (status subresource) not served - nothing to PATCH")}
           result))
    (is (= ["kubectl" "auth" "can-i" "patch" crd "--subresource=status" "--all-namespaces" "--quiet"]
           (first argvs))
        "RBAC is asked about the subresource the effect writes through")
    (is (some #(some #{"/apis/fluxcd.controlplane.io"} %) argvs)
        "discovery asks about the resource's group, not a path holding the subresource")))

(deftest the-summary-names-patch-and-delete-where-served
  (is (= [(str "kubectl patch, where the cluster serves it: " crd)
          (str "kubectl delete, where the cluster serves it: " crd)]
         (prerequisites/summary {:kubectl-can-patch-if-served [crd] :kubectl-can-delete-if-served [crd]}))))

(deftest permission-checks-ask-every-served-verb-after-the-unconditional-ones
  (is (= [["get" "secrets"] ["get" crd] ["patch" crd] ["delete" crd] ["create" "pods/exec"]]
         (runbook/permission-checks {:kubectl-can-exec ["pods"]
                                     :kubectl-can-delete-if-served [crd]
                                     :kubectl-can-patch-if-served [crd]
                                     :kubectl-can-get-if-served [crd]
                                     :kubectl-can-get ["secrets"]}))))

(deftest a-book-declaring-only-a-served-verb-reaches-a-cluster
  (doseq [key [:kubectl-can-patch-if-served :kubectl-can-delete-if-served]]
    (is (= :unpinned (runbook/cluster-access {:prerequisites {key [crd]}} nil)) (str key))))

(deftest union-joins-the-served-verbs
  (is (= {:kubectl-can-patch-if-served [crd "widgets.example.org"]}
         (prerequisites/union {:kubectl-can-patch-if-served [crd]}
                              {:kubectl-can-patch-if-served ["widgets.example.org" crd]}))))

(defn- checklist-holds?
  "Whether the whole prerequisite checklist of a spec that gets secrets and
   patches and deletes resourcesets where served holds against a cluster
   that grants every get, denies every other verb, and answers discovery
   of the fluxcd.controlplane.io group with group and its v1 version with
   version."
  [group version]
  (let [denying (cluster (atom []) false group version)]
    (shell/with-runner (commands/answering (fn [& argv]
                                             (if (and (some #{"can-i"} argv) (some #{"get"} argv))
                                               {:exit 0 :out "" :err ""}
                                               (apply denying argv))))
      (with-redefs [kubectl/resource-kind (constantly nil)
                    kubectl/current-context (constantly "ctx")
                    runbook/known-cluster-required? (constantly false)]
        (binding [*err* (java.io.StringWriter.)]
          (#'runbook/prerequisites? {:kubectl-can-get ["secrets"]
                                     :kubectl-can-patch-if-served [crd]
                                     :kubectl-can-delete-if-served [crd]}
                                    {} :unpinned))))))

(deftest a-spec-naming-a-crd-passes-without-it-and-fails-where-served-without-rights
  (is (true? (checklist-holds? group-not-found nil))
      "a cluster without the CRD holds nothing to patch or delete")
  (is (false? (checklist-holds? served-group served-version))
      "a cluster serving it needs the rights")
  (is (false? (checklist-holds? group-unanswered nil))
      "an unanswered discovery confirms nothing"))

;; --- gumshoe.testing.prerequisites ---------------------------------------------------

(def ^:private argvs
  [["kubectl" "--context=ctx" "--request-timeout=30s" "get" "secrets" "sh.helm.release.v1.wiki.v2"
    "--namespace=wiki" "--ignore-not-found" "--output=jsonpath={.data.release}"]
   ["kubectl" "--context=ctx" "get" crd "--all-namespaces" "--output=json"]
   ["kubectl" "--context=ctx" "get" "--raw" "/apis/fluxcd.controlplane.io"]
   ["kubectl" "--context=ctx" "auth" "can-i" "get" "nodes" "--all-namespaces" "--quiet"]
   ["kubectl" "--context=ctx" "--namespace" "wiki" "get" "configmap/settings,deployment.apps" "-o" "json"]
   ["kubectl" "--context=ctx" "--namespace=wiki" "patch" "helmreleases.helm.toolkit.fluxcd.io" "wiki"]])

(deftest the-reads-are-the-types-of-each-get
  (is (= #{"secrets" crd "configmap" "deployment.apps"} (prereqs/kubectl-reads argvs))
      "discovery, can-i and writes are not reads of a type"))

(deftest a-read-no-prerequisite-declares-is-named
  (is (= ["configmap" "deployment.apps" "secrets"]
         (prereqs/undeclared-reads {:kubectl-can-get-if-served [crd]} argvs)))
  (is (= ["deployment.apps"]
         (prereqs/undeclared-reads {:kubectl-can-get ["secrets"] :kubectl-can-get-if-served [crd]}
                                   argvs #{"configmap"})))
  (testing "negative control: a type declared for another verb is still undeclared"
    (is (= [crd] (prereqs/undeclared-reads {:kubectl-can-get ["secrets" "configmap" "deployment.apps"]
                                            :kubectl-can-patch [crd]}
                                           argvs)))))
