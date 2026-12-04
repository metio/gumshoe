;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns runbooks.flux.drift
  "Diffs what a HelmRelease applied against what is live, field by field.

   The Drifted condition names which objects differ; it does not say what
   differs in them, and that is the part that decides the fix. A field only one
   side writes is drift to re-apply. A field two writers each set is a
   double-write to remove from one of them. A field the CRD defaults, which the
   chart has always set to the same value, is neither: Helm patches only what
   changed between manifests, so an upgrade never corrects it.

   kubectl diff shows the differences as a patch would; the verdict comes from
   comparing every object of the manifest with its live object over the
   fields the manifest sets (gumshoe.tools.flux-drift). The book says the live
   objects match only when every one of them was read and matches; an object
   it could not read or compare is named, and the run fails instead of
   reporting no differences.

   Drifted=False is not read as \"nothing drifted\" on its own. A release
   whose dry-run fails reports Ready=False with reason StateError (\"unable
   to determine cluster state\") and Drifted=False at the same time:
   helm-controller compared nothing. Such a release is named with Ready's
   message, and the run never ends in no differences for it."
  (:require [clojure.string :as str]
            [gumshoe.conditions :as conditions]
            [gumshoe.kube-context :as kube-context]
            [gumshoe.kubectl :as kubectl]
            [gumshoe.reads.result :as result]
            [gumshoe.runbook :as runbook]
            [gumshoe.select :as select]
            [gumshoe.shell :as shell]
            [gumshoe.stdout :as stdout]
            [gumshoe.tools.flux :as flux]
            [gumshoe.tools.flux-drift :as drift]
            [gumshoe.tools.flux-retire :as retire]))

(def helmrelease-select
  "The HelmRelease to compare. Its candidates are defined below, so the
   action adds them."
  {:mode :namespaced :label "HelmRelease" :namespace-flag :namespace :name-flag :name
   :empty-message "no HelmRelease exists"
   :on-empty :fail})

(def options
  (select/options helmrelease-select))

(def prerequisites
  {:installed-tools ["kubectl" "helm" "fzf"]
   :cluster-capabilities [:flux]
   :kubectl-can-get [flux/helmrelease-type]})

(defn drifted?
  [release]
  (conditions/holds? release "Drifted"))

(defn drift-state
  "Pure: what the release's conditions say about its drift, as
   {:state :drifted|:undetermined|:not-drifted :message <the condition's
   message>}. Ready=False with reason StateError means helm-controller
   could not determine the cluster state, so Drifted says nothing then,
   whatever its status."
  [release]
  (let [ready (conditions/condition release "Ready")]
    (cond
      (and (= "False" (:status ready)) (= "StateError" (:reason ready)))
      {:state :undetermined :message (:message ready)}

      (drifted? release)
      {:state :drifted :message (:message (conditions/condition release "Drifted"))}

      :else {:state :not-drifted})))

(defn drifted-first
  "Releases reporting Drifted first, then those whose cluster state could
   not be determined, so the interesting ones head the picker."
  [context]
  (let [releases (kubectl/items-of (kubectl/get-all context flux/helmrelease-type))
        rank {:drifted 0 :undetermined 1 :not-drifted 2}]
    (mapv kubectl/namespace-name-of
          (sort-by #(rank (:state (drift-state %))) releases))))

(def ^:private reading
  ["a field only one side writes is drift: force a re-apply with"
   "reconcile.fluxcd.io/forceAt, or turn on driftDetection.mode: enabled."
   "a field two writers both set is a double-write: remove it from one."
   "Helm patches only what changed between manifests, so a field whose desired"
   "value never changed is never corrected by an upgrade - and an object deleted"
   "from the cluster is not recreated by one either."])

(defn show-diff
  "Prints kubectl diff's patch of the manifest against the live objects.
   kubectl diff exits 1 when differences exist, which is the answer rather
   than a failure; above 1 it failed, which is said, since the verdict does
   not rest on it."
  [context namespace manifest]
  (let [{:keys [out err exit]} (shell/execute-with-stdin
                                manifest "kubectl" (str "--context=" context)
                                "-n" namespace "diff" "-f" "-")]
    (when-not (str/blank? out) (println out))
    (when (> exit 1)
      (stdout/warn (str "kubectl diff failed, so no patch is shown: "
                        (or (not-empty (str/trim (str err))) (str "exit " exit)))))))

(defn report-comparison
  "Prints the objects that do not match and the verdict over compared, as
   gumshoe.tools.flux-drift judges them. True when the comparison finished,
   whether or not something differs; false when an object was not
   compared, or when every object matches but state-error, Ready's message
   for a release whose cluster state helm-controller could not determine,
   is given."
  ([compared] (report-comparison compared nil))
  ([compared state-error]
   (doseq [line (drift/lines compared)]
     (stdout/err-println line))
   (case (drift/verdict compared)
     :matches
     (if state-error
       (do (stdout/error (format "each of the %d objects matches the stored manifest, but helm-controller could not determine the release's cluster state, so this is not a verdict on the release: %s"
                                 (count compared) state-error))
           false)
       (do (stdout/ok (format "no differences: each of the %d objects the release applied matches what is live"
                              (count compared)))
           true))

     :differs
     (do (stdout/print-section-marker)
         (doseq [line reading] (stdout/ok line))
         true)

     :not-compared
     (let [missed (filter #(#{:unread :unchecked} (:state %)) compared)]
       (stdout/error (if (empty? compared)
                       "the manifest holds no object to compare"
                       (format "%d of the %d objects were NOT compared, so this is not a verdict on the release - read the lines above"
                               (count missed) (count compared))))
       false))))

(defn report-diff
  "Shows kubectl diff's patch, then compares every object of manifest with
   its live object in namespace and reports the verdict (report-comparison).
   A manifest that does not parse is not compared."
  ([context namespace manifest] (report-diff context namespace manifest nil))
  ([context namespace manifest state-error]
   (let [{:keys [documents problem]} (retire/manifest-documents manifest)]
     (if problem
       (do (stdout/error (str "could not compare the release: " problem)) false)
       (do (show-diff context namespace manifest)
           (report-comparison (drift/compare-release context namespace documents) state-error))))))

(defn read-release
  "{:release <the HelmRelease>} or {:unread <why>}: the HelmRelease read
   strictly, so a read that did not answer is never taken for a release
   without a Drifted condition, and one that no longer exists is said so."
  [context namespace name target]
  (try
    (if-let [release (binding [kubectl/*strict-reads* true]
                       (kubectl/get-namespaced-resource context namespace flux/helmrelease-type name))]
      {:release release}
      {:unread (format "HelmRelease %s no longer exists" target)})
    (catch clojure.lang.ExceptionInfo e
      (if (result/unread-exception? e)
        {:unread (format "could not read HelmRelease %s - %s" target (ex-message e))}
        (throw e)))))

(defn read-manifest
  "{:manifest <text>} or {:unread <why>}: what Helm stored for the release.
   A helm that failed reports its own error; only one that answered with
   nothing is an absent manifest."
  [context storage helm-name]
  (let [{:keys [exit out err]} (shell/execute "helm" (str "--kube-context=" context)
                                              "-n" storage "get" "manifest" helm-name)]
    (cond
      (not (zero? exit))
      {:unread (format "helm get manifest %s in %s failed: %s" helm-name storage
                       (or (not-empty (str/trim (str err))) (str "exit " exit)))}

      (str/blank? out)
      {:unread (format "helm has no manifest for release %s in %s" helm-name storage)}

      :else {:manifest out})))

(defn compare-release
  "Reads the HelmRelease `target` and diffs what Helm stored for it against
   what is live. Stops with the reason when the release or its manifest
   could not be read, before printing anything about its drift."
  [context target]
  (let [{:keys [namespace name]} (kubectl/namespace-name-map target)
        {:keys [release unread]} (read-release context namespace name target)]
    (if unread
      (do (stdout/error unread) false)
      ;; targetNamespace renames the release and moves its objects,
      ;; while Helm's records stay in the storage namespace
      (let [helm-name (flux/release-name release)
            storage (flux/storage-namespace release)
            objects (flux/release-namespace release)
            {:keys [state message]} (drift-state release)
            state-error (when (= :undetermined state) (or message "Ready=False (StateError)"))]
        (stdout/print-section-marker)
        (case state
          :undetermined (stdout/warn (format "%s could not determine its cluster state, so its Drifted condition says nothing - diffing anyway:%n%s"
                                             target state-error))
          :drifted (stdout/ok (format "%s reports drift:%n%s" target message))
          (stdout/ok (format "%s reports no drift - diffing anyway" target)))
        (stdout/print-section-marker)
        (let [{:keys [manifest unread]} (read-manifest context storage helm-name)]
          (if unread
            (do (stdout/error unread) false)
            (report-diff context objects manifest state-error)))))))

(defn- show-drift
  [opts _ctx]
  (let [context (kube-context/current-context)
        target (select/pick (assoc helmrelease-select :candidates drifted-first) opts context)]
    (if (nil? target)
      false
      (compare-release context target))))

(runbook/execute!
 {:description "Diffs what a HelmRelease applied against what is live, field by field"
  :options options
  :prerequisites prerequisites
  :announce? false
  :action show-drift})
