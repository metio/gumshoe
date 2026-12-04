;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns runbooks.kubernetes.statefulsets.enlarge-volumes
  "Grows the volumes of any StatefulSet. A volumeClaimTemplate is immutable,
   so the PVCs are enlarged, the StatefulSet is deleted with its pods
   orphaned, and it is recreated with the new template - after which
   everything matches again. The claims a StatefulSet scaled down keeps for
   its higher ordinals are grown too, so a later scale-up mounts them at the
   new size; they are verified once the cluster shows it took their resize
   up, since a claim no pod mounts may finish growing only when a pod
   mounts it. The full plan is validated first, the change
   runs as an effect plan (so --dry-run shows it), the StatefulSet is pinned
   between the confirmation and the effect, a failure part-way prints what
   it left behind, and the result is verified volume by volume."
  (:require [gumshoe.interact :as interact]
            [gumshoe.kube-context :as kube-context]
            [gumshoe.kubectl :as kubectl]
            [gumshoe.mutation :as mutation]
            [gumshoe.outcome :as outcome]
            [gumshoe.runbook :as runbook]
            [gumshoe.select :as select]
            [gumshoe.stdout :as stdout]
            [gumshoe.storage :as storage]))

(def prerequisites
  {:installed-tools ["kubectl" "fzf"]
   :cluster-capabilities []
   :kubectl-can-get ["statefulsets" "persistentvolumeclaims" "storageclasses" "pods"]
   :kubectl-can-patch ["persistentvolumeclaims"]
   :kubectl-can-create ["statefulsets"]
   :kubectl-can-delete ["statefulsets"]})

(def statefulset-select
  {:mode :namespaced
   :label "StatefulSet"
   :candidates (fn [context] (kubectl/namespaces-names (kubectl/get-all context "statefulsets")))
   :namespace-flag :namespace
   :name-flag :statefulset
   :empty-message "there is no StatefulSet to enlarge"
   :on-empty :fail})

(def options
  (select/options
   statefulset-select
   {:statefulset {:desc "The StatefulSet to enlarge - interactive selection when omitted"}
    :template {:desc "The volume claim template to enlarge - interactive selection when omitted"
               :alias :t
               :coerce :string}
    :capacity {:desc "The new storage capacity (bare numbers mean Gi)"
               :alias :c
               :require true
               :coerce :string}}))

(defn- read-strictly
  "{:values <what read returns>} or {:unread <why>}, read as mutation/derived
   reads, so a read that did not answer is never planned from as an absent
   object."
  [read]
  (mutation/derived (fn [_] (read)) nil))

(defn- unread!
  [why]
  (stdout/error (format "could not read what the change rests on - %s" why))
  false)

(defn- planned
  "The expansion plan for the claims of template-name, with every problem
   that must stop it, read strictly."
  [context cluster namespace statefulset template-name capacity]
  (read-strictly
   #(let [pvcs {:items (kubectl/filter-list
                        (kubectl/get-all context "persistentvolumeclaims")
                        (fn [pvc] (= namespace (kubectl/namespace-of pvc))))}
          plan (storage/expansion-plan
                {:pvc-names (storage/statefulset-claim-names statefulset template-name pvcs)
                 :pvcs pvcs
                 :storage-classes (kubectl/get-all context "storageclasses")
                 :capacity capacity})]
      ;; Second-level prerequisites: the book's :prerequisites already proved
      ;; the generic ability to do this (get PVCs/storage classes, patch
      ;; PVCs). These are the checks that depend on WHAT was selected - the
      ;; chosen PVCs' storage class allows expansion, the sizes are sane, and
      ;; the storage backend (a ceph pool's free capacity) has room for this
      ;; growth. They fail closed, so an unverifiable backend blocks the resize.
      {:plan plan
       :retained (set (remove (set (storage/statefulset-pvc-names statefulset template-name)) (map :pvc plan)))
       :problems (into (into (storage/expansion-problems plan)
                             (storage/unclaimed-template-names statefulset template-name pvcs))
                       (storage/resize-preflight-problems
                        {:context context :cluster cluster :namespace namespace :plan plan}))})))

(defn change
  "The confirmed change that grows the claims of plan to capacity. The
   StatefulSet is the change's subject: read again right before the
   confirmation, so the manifest applied again is the one confirmed, and
   pinned, so it is refused when the StatefulSet changed meanwhile. The kept
   claims are read in the refusal, the last read before the effect, and the
   post-check judges them against that reading, so nothing they carried
   before the change counts for or against it."
  [{:keys [context cluster target template capacity plan retained applied-before]}]
  (let [{:keys [namespace name]} (kubectl/namespace-name-map target)
        steps (fn [object] (storage/statefulset-resize-steps context object template capacity plan))
        kept (storage/kept-claim-names plan retained)
        baseline (atom nil)]
    {:title "enlarge volumes"
     :select statefulset-select
     :subject {:type "statefulsets"}
     :confirm {:action (format "enlarge the volumes of StatefulSet %s to %s - the StatefulSet is deleted (pods orphaned) and recreated"
                               target capacity)
               :destructive? true}
     :refusal (fn [_]
                (when (seq kept)
                  (storage/kept-claims-refusal
                   (reset! baseline (storage/kept-claims-baseline context namespace kept)))))
     :items (fn [_] (map :pvc plan))
     :announce (fn [_] (format "Enlarge volumes of StatefulSet %s to %s" target capacity))
     :effect (fn [{:keys [object]}] (storage/plan-of (steps object)))
     :verify (fn [_] (storage/statefulset-checks context cluster namespace name template capacity plan retained baseline))
     :recovery (fn [{:keys [object applied]}]
                 (let [steps (steps object)
                       applied (- (or applied 0) applied-before)]
                   (storage/statefulset-recovery
                    {:context context :target target
                     :state (when (#{:delete :gone} (:stage (:stopped (storage/progress steps applied))))
                              (storage/statefulset-state context namespace name))}
                    steps applied)))}))

(defn- enlarge
  [opts {:keys [announcement-data]}]
  (let [context (kube-context/current-context)
        cluster (kube-context/current-cluster)
        capacity (storage/normalize-capacity (:capacity opts))]
    (if-let [target (select/pick statefulset-select opts context)]
      (let [{:keys [namespace name]} (kubectl/namespace-name-map target)
            {statefulset :values unread :unread}
            (read-strictly #(kubectl/get-namespaced-resource context namespace "statefulsets" name))
            templates (mapv #(-> % :metadata :name) (-> statefulset :spec :volumeClaimTemplates))]
        (cond
          unread (unread! unread)

          (empty? templates)
          (do (stdout/error (format "StatefulSet %s has no volume claim templates" target)) false)

          :else
          (if-let [template (interact/choose-one "Template" templates (:template opts))]
            (let [{{:keys [plan problems retained]} :values unread :unread}
                  (planned context cluster namespace statefulset template capacity)]
              (if unread
                (unread! unread)
                (do (stdout/print-section "📋 Preflight")
                    (doseq [{:keys [pvc current target]} plan]
                      (stdout/err-println (format "  plan: %s: %s -> %s%s" pvc current target
                                                  (if (contains? retained pvc)
                                                    " (kept from a replica that does not run now)"
                                                    ""))))
                    (if (seq problems)
                      (do (doseq [problem problems] (stdout/error problem))
                          (stdout/err-println "Refusing: a second-level prerequisite failed - nothing was changed.")
                          false)
                      (mutation/run-on! (change {:context context :cluster cluster :target target
                                                 :template template :capacity capacity :plan plan
                                                 :retained retained
                                                 :applied-before (outcome/applied-count)})
                                        target opts announcement-data)))))
            (do (stdout/error "no volume claim template selected") false))))
      false)))

(runbook/execute!
 {:description "Grows the volumes of any StatefulSet via orphan-delete and recreate"
  :options options
  :prerequisites prerequisites
  :action enlarge})
