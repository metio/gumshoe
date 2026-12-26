;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns gumshoe.detectives.gitops
  "Workloads no GitOps controller manages. Such a workload was applied by hand
   or by a pipeline, so nothing reconciles it back when it drifts, and a
   rebuild from the repository leaves it out.

   Each controller marks what it applies: Flux's kustomize- and helm-controller
   label every object with <group>/name and <group>/namespace, so does the
   StageSet controller, and Argo CD's default annotation tracking writes
   argocd.argoproj.io/tracking-id. Argo CD's label tracking writes only
   app.kubernetes.io/instance, which Helm charts set as well, so it cannot be
   told apart and such workloads read as unmanaged. Helm records its release in
   meta.helm.sh annotations; a Helm release outside GitOps is reproducible from
   its chart but still applied by hand, which makes it the softer finding.

   Workloads with an owner are left to their owner (an operator's custom
   resource is what GitOps would manage), and kube-system is left to the
   installer that set the cluster up.

   A workload read that did not answer is named in one cluster finding instead
   of being counted as no workloads, and the cluster-wide verdict is given only
   when every workload read answered."
  (:require [clojure.string :as str]
            [gumshoe.evidence :as evidence]
            [gumshoe.kubectl :as kubectl]))

(def workload-types
  [["deployments" "Deployment"] ["statefulsets" "StatefulSet"] ["daemonsets" "DaemonSet"] ["cronjobs" "CronJob"]])

(def ^:private owner-label-groups
  [["kustomize.toolkit.fluxcd.io" "Flux Kustomization"]
   ["helm.toolkit.fluxcd.io" "Flux HelmRelease"]
   ["stages.metio.wtf" "StageSet"]])

(def ^:private skipped-namespaces #{"kube-system"})

(defn manager
  "Who applies an object: {:kind :gitops|:helm :by description}, or nil."
  [object]
  (let [{:keys [labels annotations]} (:metadata object)
        label #(get labels (keyword %))
        annotation #(get annotations (keyword %))]
    (or (some (fn [[group what]]
                (when-let [name (label (str group "/name"))]
                  {:kind :gitops
                   :by (str what " " (str/join "/" (remove str/blank? [(label (str group "/namespace")) name])))}))
              owner-label-groups)
        (when-let [tracking (annotation "argocd.argoproj.io/tracking-id")]
          {:kind :gitops :by (str "Argo CD Application " (first (str/split tracking #":")))})
        (when-let [release (or (annotation "meta.helm.sh/release-name")
                               (when (= "Helm" (label "app.kubernetes.io/managed-by")) (label "app.kubernetes.io/instance")))]
          {:kind :helm :by (str "Helm release " release)}))))

(defn- candidates
  [evidence]
  (for [[type kind] workload-types
        :when (evidence/answered? (get evidence type))
        object (kubectl/items-of (get evidence type))
        :when (and (empty? (-> object :metadata :ownerReferences))
                   (not (skipped-namespaces (-> object :metadata :namespace))))]
    [kind object]))

(defn- unanswered-kinds
  "The plural kinds whose read did not answer, in workload-types order."
  [evidence]
  (vec (for [[type kind] workload-types
             :when (evidence/missing? (get evidence type))]
         (str kind "s"))))

(defn- and-list
  "A, A and B, or A, B and C."
  [words]
  (if (next words)
    (str (str/join ", " (butlast words)) " and " (last words))
    (str (first words))))

(defn- unjudged-finding
  "The cluster finding naming the kinds that were not read. It adds that none
   of the workloads read carries a marker when that is so."
  [unanswered workloads gitops-seen?]
  {:severity :info
   :component "cluster"
   :summary "GitOps coverage could not be judged for every workload type"
   :hint (str "the " (and-list unanswered) " read" (when (next unanswered) "s")
              " did not answer, so whether those workloads are managed by a GitOps controller is unknown"
              (when (and (seq workloads) (not gitops-seen?))
                (format "; none of the %d workloads outside kube-system that were read carries a Flux, Argo CD or StageSet marker"
                        (count workloads))))})

(defn- workload-findings
  "A finding for every workload no GitOps controller manages, in a cluster
   known to use GitOps."
  [managed]
  (for [[kind object who] managed
        :when (not= :gitops (:kind who))]
    (if who
      {:severity :info
       :component (kubectl/namespace-name-of object)
       :summary (format "%s is installed by Helm outside GitOps" kind)
       :hint (str (:by who) " - an upgrade or rollback is a manual helm command and nothing reverts drift; move the release into a HelmRelease or an Application")}
      {:severity :warning
       :component (kubectl/namespace-name-of object)
       :summary (format "%s is managed by no GitOps controller" kind)
       :hint "it carries no Flux, Argo CD, StageSet or Helm marker, so it was applied by hand - nothing reverts drift, and rebuilding the cluster from its repository leaves it out"})))

(defn detect-unmanaged-workloads
  [evidence]
  (let [workloads (candidates evidence)
        managed (map (fn [[kind object]] [kind object (manager object)]) workloads)
        gitops-seen? (some #(= :gitops (:kind (nth % 2))) managed)
        unanswered (unanswered-kinds evidence)]
    (cond
      (= (count workload-types) (count unanswered)) []

      (seq unanswered)
      (cons (unjudged-finding unanswered workloads gitops-seen?)
            (when gitops-seen? (workload-findings managed)))

      (empty? workloads) []

      (not gitops-seen?)
      [{:severity :info
        :component "cluster"
        :summary "No workload is managed by a GitOps controller"
        :hint (format "none of the %d Deployments, StatefulSets, DaemonSets and CronJobs outside kube-system carries a Flux, Argo CD or StageSet marker - if this cluster uses GitOps, its controller does not label what it applies"
                      (count workloads))}]

      :else (workload-findings managed))))

(def detectives
  [{:name "gitops-coverage"
    :description "Workloads no GitOps controller manages, and Helm releases installed outside GitOps"
    :requires (mapv first workload-types)
    :detect detect-unmanaged-workloads}])
