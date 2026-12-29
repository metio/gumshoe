;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns gumshoe.tools.flux-uninstall
  "Uninstalling a Flux-managed Helm release for good, as the steps of one
   playbook: the terminal counterpart to gumshoe.tools.flux-storage's
   reset, which reinstalls.

   1. the object that renders the HelmRelease - the Kustomization or
      ResourceSet whose status.inventory lists it - is suspended first, so
      it cannot re-apply the HelmRelease while the release is taken apart
   2. the HelmRelease is suspended, and the steps wait for a Helm action
      already running to finish
   3. the release's workloads go, then its volumes with their data, so no
      pod still mounts a claim being deleted
   4. helm uninstall deletes what the release's stored manifest still
      lists, and the Helm storage is dropped and confirmed empty

   Nothing is resumed. The HelmRelease and its owner stay suspended, so
   Flux reinstalls nothing; removing them from their source, or resuming
   them to install the release afresh, is the operator's next decision.

   Every step from the workloads on refuses while the owner or the
   HelmRelease is not suspended (suspension-refusal), while a Helm action
   is running, and on an observation that did not answer, so a step never
   deletes what a controller is about to re-create or acts on a guess.

   A release whose Helm storage and objects live in two namespaces, as a
   HelmRelease with a targetNamespace has them, is refused in the opening
   step, before anything is suspended, and by every deleting step
   (namespaces-refusal): helm uninstall takes one namespace for both.
   helm-controller keeps the two apart, so the refusal sends the operator to
   deleting the HelmRelease while it is not suspended.

   The steps are the flux-storage fragments - owner discovery, the
   running-action judgement, the Helm-stamped workload and volume discovery
   with the claims made from volumeClaimTemplates, the suspend and delete
   builders - composed with this playbook's titles, confirmations, the
   namespace and suspension guards and one step of its own, the uninstall.
   The flux-storage delete fragments carry neither guard, so a casebook that
   runs them before `uninstall` composes `one-namespace` and `suspended` into
   each. A casebook adds steps at `positions` through (steps extra) or
   (playbook-with extra)."
  (:require [clojure.string :as str]
            [gumshoe.change :as change]
            [gumshoe.effect :as effect]
            [gumshoe.kubectl :as kubectl]
            [gumshoe.playbook :as playbook]
            [gumshoe.select :as select]
            [gumshoe.stdout :as stdout]
            [gumshoe.tools.flux :as flux]
            [gumshoe.tools.flux-storage :as storage]))

;; --- the suspension guard -------------------------------------------------------------

(defn- release-label [release]
  (str (kubectl/namespace-of release) "/" (kubectl/name-of release)))

(defn suspension-refusal
  "Why a deleting step must not run on the observation `observed` (as
   gumshoe.tools.flux-storage/observe returns it), or nil: the cluster did
   not answer, the HelmRelease cannot be read, more than one object lists
   it, its owner is not suspended, or it is not suspended itself. A
   release nothing lists has no owner to wait for."
  [{:keys [release owners owner unread]}]
  (cond
    unread
    (str "the cluster did not answer, so whether the HelmRelease and its owner are suspended is unknown - " unread)

    (nil? release)
    "the HelmRelease cannot be read, so whether it is suspended is unknown"

    (storage/owners-refusal owners)
    (storage/owners-refusal owners)

    (and owner (not (storage/owner-suspended? (:kind owner) (:object owner))))
    (format "%s %s/%s, which renders HelmRelease %s, is not suspended - it would re-apply what this step removes"
            (:kind owner) (:namespace owner) (:name owner) (release-label release))

    (not (true? (-> release :spec :suspend)))
    (format "HelmRelease %s is not suspended - helm-controller would install again what this step removes"
            (release-label release))))

(def suspended
  "The fragment every deleting step composes in: its refusal is
   suspension-refusal over the step's observation."
  {:refusal (fn [{:keys [observed]}] (suspension-refusal observed))})

;; --- the namespace guard --------------------------------------------------------------

(defn namespaces-refusal
  "Why the release of the observation `observed` (as
   gumshoe.tools.flux-storage/observe returns it) cannot be uninstalled with
   the Helm CLI, as messages, or nil: its storage and its objects live in two
   namespaces. The messages name the limitation, the way through
   helm-controller, and what that way leaves behind when the storage is
   empty. An observation without a release is nil here; the guards on reads
   refuse it."
  [{:keys [release release-namespace storage-namespace]}]
  (when (and release (not= release-namespace storage-namespace))
    [(format (str "HelmRelease %s keeps its Helm storage in %s and its objects in %s. helm uninstall takes one namespace"
                  " for both, so it would look in %s for the objects whose manifest names no namespace and leave them behind in %s")
             (release-label release) storage-namespace release-namespace storage-namespace release-namespace)
     (format (str "helm-controller keeps the two apart and uninstalls the release when the HelmRelease is deleted while it is"
                  " not suspended. Removing it from its source deletes it only where its owner prunes; elsewhere delete it once"
                  " nothing renders it. Afterwards check %s for objects left behind, and delete the claims its StatefulSets"
                  " made from their volumeClaimTemplates by hand")
             release-namespace)
     (format (str "when Helm holds no revision in %s any more, helm-controller takes the release as uninstalled and deletes"
                  " nothing, so find and delete what is left in %s by hand")
             storage-namespace release-namespace)]))

(def one-namespace
  "The fragment every deleting step composes in: its refusal is
   namespaces-refusal over the step's observation."
  {:refusal (fn [{:keys [observed]}] (namespaces-refusal observed))})

;; --- the uninstall ------------------------------------------------------------------

(defn uninstall-args
  "The helm command that uninstalls the observed release, waiting up to the
   HelmRelease's spec.timeout for the objects it deletes to go. Its one
   namespace is the one that holds both the storage and the objects, which
   namespaces-refusal ensures."
  [context {:keys [release release-name storage-namespace]}]
  ["helm" (str "--kube-context=" context) "uninstall" release-name
   (str "--namespace=" storage-namespace) "--wait"
   (str "--timeout=" (flux/helm-timeout-seconds release) "s")])

(defn uninstalled?
  "Whether Helm holds no revision of the release at all, read and answered:
   helm uninstall would fail on such a release, so the step is done."
  [rows]
  (= [] rows))

(defn no-deployed-revision?
  "Whether the rows, read and answered, hold no deployed revision."
  [rows]
  (and (some? rows) (not-any? #(= "deployed" (:status %)) rows)))

(defn uninstall
  "The fragment that runs helm uninstall for the release and waits until
   Helm holds no deployed revision of it. It is done, and skipped, when Helm
   holds no revision of the release at all; a storage read that did not
   answer is never done. It refuses as the deleting flux-storage fragments
   do: on an observation that did not answer and while a Helm action is
   running, and on a release whose storage and objects live in two
   namespaces (namespaces-refusal). Its effect is destructive. The storage
   is read in :done and the post-check, never in the effect, which builds
   the plan the operator approves from what was derived alone."
  ([observe!] (uninstall observe! nil))
  ([observe! opts]
   (change/compose
    (storage/observing observe! opts)
    one-namespace
    {:prerequisites {:installed-tools ["helm"]}
     :precondition storage/deletable?
     :items (storage/unless-unread
             (fn [{:keys [observed]}]
               [(format "helm uninstall %s in %s: delete every object its stored manifest still lists, and its revisions"
                        (:release-name observed) (:storage-namespace observed))]))
     :effect (change/destructive
              "gumshoe.tools.flux-uninstall/uninstall"
              (fn [{:keys [context observed]}]
                (effect/plan (apply effect/cmd (uninstall-args context observed)))))
     :done (fn [{:keys [context observed]}] (uninstalled? (storage/revisions context observed)))
     :verify (fn [{:keys [context observed]}]
               [{:description (format "Helm holds no deployed revision of %s" (:release-name observed))
                 :timeout (:deletion (storage/waits observed)) :interval 5
                 :check #(no-deployed-revision? (storage/revisions context observed))}])})))

;; --- recovery -----------------------------------------------------------------------

(defn- suspended-objects
  [{:keys [release owner]}]
  (concat
   (when (true? (-> release :spec :suspend))
     [(str "HelmRelease " (release-label release))])
   (when (and owner (storage/owner-suspended? (:kind owner) (:object owner)))
     [(str (:kind owner) " " (:namespace owner) "/" (:name owner))])))

(defn recovery-text
  "What a failed step leaves behind, from an observation taken at the
   failure: which of the HelmRelease and its owner stay suspended, which
   is how the book means to leave them, and how to finish."
  [target {:keys [release unread] :as observed}]
  (cond
    unread
    (str "The cluster did not answer (" unread "), so whether HelmRelease " target
         " and its owner are still suspended is unknown. Read both before going on:"
         " while either is not suspended, Flux may install the release again.")

    (nil? release)
    (str "HelmRelease " target " cannot be read. Check whether the Kustomization or ResourceSet"
         " that rendered it is still suspended.")

    :else
    (let [held (suspended-objects observed)]
      (str/join "\n"
                (concat
                 (if (seq held)
                   [(str "These stay suspended, as this book leaves them: " (str/join ", " held) ".")]
                   [(str "Neither HelmRelease " target " nor its owner is suspended: Flux may install the release again.")])
                 ["The release's workloads, volumes and Helm storage stay as the steps before this one left them."
                  "Running this book again repeats every step; one whose objects are gone deletes nothing. It no"
                  "longer finds the claims a StatefulSet it already deleted made from its volumeClaimTemplates;"
                  "delete those by hand."])))))

(defn recovery
  "The :recovery of every changing step and of the playbook: it reads the
   HelmRelease and its owner again at the failure."
  [{:keys [context target]}]
  (recovery-text target (storage/observe context target)))

;; --- the steps ----------------------------------------------------------------------

(defn- report-step
  "storage/report-step, which also stops the run on namespaces-refusal: the
   first step that changes anything already suspends the owner."
  [observe!]
  (assoc (storage/report-step observe!)
         :check (fn [{:keys [context target]}]
                  (let [observed (observe! context target)]
                    (and (storage/report! context observed)
                         (let [why (namespaces-refusal observed)]
                           (run! #(stdout/error (str "refusing: " %)) why)
                           (nil? why)))))))

(defn- anchored
  "The playbook's steps in the order they must run, each paired with the
   position a caller's steps take right after it, or nil where none may go."
  []
  (let [observe! (storage/observer)
        opts {:recovery recovery}
        titled (fn [title confirm & parts] (apply change/compose {:title title :confirm confirm} parts))]
    [[nil (report-step observe!)]

     [nil
      (titled "⏸  Suspend the owner (Kustomization or ResourceSet) that renders the HelmRelease"
              {:action "suspend the owner that renders the HelmRelease" :destructive? false}
              (storage/suspend-owner observe! opts))]

     [:after-suspend
      (titled "⏸  Suspend the HelmRelease and wait for a running action to finish"
              {:action "suspend the HelmRelease" :destructive? false}
              (storage/suspend-release observe! opts))]

     [:after-workloads
      (titled "🗑  Delete the release's workloads"
              {:action "delete the release's workloads" :destructive? true}
              (storage/delete-workloads observe! opts)
              one-namespace
              suspended)]

     [:after-volumes
      (titled "🗑  Delete the release's volumes"
              {:action "delete the release's volumes - their data is lost" :destructive? true :separately? true}
              (storage/delete-volumes observe! opts)
              one-namespace
              suspended)]

     [:after-uninstall
      (titled "🗑  Uninstall the Helm release"
              {:action "uninstall the Helm release" :destructive? true}
              (uninstall observe! opts)
              one-namespace
              suspended)]

     [:after-storage
      (titled "🗑  Delete what is left of the Helm storage and confirm it is empty"
              {:action "delete the release's Helm storage" :destructive? true}
              (storage/delete-storage observe! (assoc opts :item #(format "delete every Helm revision Secret of %s in %s that the uninstall left" %1 %2)))
              one-namespace
              suspended)]]))

(def positions
  "Where a caller's steps may go, in run order, each named for the step it
   follows: the HelmRelease is suspended, its workloads are deleted, its
   volumes are deleted, it is uninstalled, its storage is confirmed empty."
  (playbook/positions (anchored)))

(defn steps
  "The playbook's steps, in the order they must run. `extra` maps a name from
   `positions` to the steps a caller adds there, such as objects of the
   release that carry no meta.helm.sh annotations:

     (steps {:after-volumes [delete-database-step]})

   An unknown position throws when the steps are built, so a book that asks
   for one fails as it loads."
  ([] (steps nil))
  ([extra]
   (playbook/with-extra (anchored) extra {:of "the flux-uninstall steps"})))

(def playbook
  {:description "Uninstalls a Flux-managed Helm release for good and leaves its HelmRelease and owner suspended"
   :options (select/options storage/helmrelease-select)
   :select storage/helmrelease-select
   :confirm {:action "suspend its owner and the HelmRelease, delete the release's workloads and volumes, uninstall it and drop its Helm storage - nothing is resumed"
             :destructive? true}
   :recovery recovery
   :steps (steps)})

(defn playbook-with
  "The playbook with the caller's steps at named positions, as `steps` takes
   them: (playbook-with {:after-volumes [delete-database-step]})."
  [extra]
  (assoc playbook :steps (steps extra)))
