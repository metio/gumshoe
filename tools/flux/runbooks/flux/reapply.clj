;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns runbooks.flux.reapply
  "Replaces the live objects of a HelmRelease that differ from what its
   release rendered with the rendered objects.

   Helm upgrades a release by patching the difference between the manifest
   it applied last and the new one. A field whose rendered value never
   changed between revisions is never in that patch, so a live value that
   differs from it stays: an adopted object keeps what the previous
   deployment system wrote (listener names, a route's sectionName) through
   every upgrade, and flux/drift reports it while nothing corrects it. A
   forced release (reconcile.fluxcd.io/forceAt) runs the same upgrade with
   the release's own upgrade options, so it is no remedy on its own.

   This book reads the manifest Helm stored for the release, compares every
   object of it with its live object over the fields the manifest sets
   (gumshoe.tools.flux-drift), and replaces each object that differs with
   one `kubectl replace` of the rendered object. The replacement keeps the
   live object's identity, resourceVersion, owner references, finalizers,
   and its labels and annotations with the rendered ones over them, so
   Helm's ownership stays and an object changed after the confirmation
   fails the replace instead of being overwritten. A replace rewrites the
   whole object: a routing object may detach its traffic until its
   controller has handled the new spec, so the change is destructive.

   It refuses when the manifest or a live object could not be read or
   compared, and when a rendered object is not live, since a replace only
   rewrites an object that exists. A release whose objects all match is
   already done. The post-check compares every object of the manifest
   again and holds once each one matches."
  (:require [briko.json :as json]
            [clojure.string :as str]
            [gumshoe.effect :as effect]
            [gumshoe.kubectl :as kubectl]
            [gumshoe.mutation :as mutation]
            [gumshoe.reads.result :as result]
            [gumshoe.select :as select]
            [gumshoe.tools.flux :as flux]
            [gumshoe.tools.flux-drift :as drift]
            [gumshoe.tools.flux-retire :as retire]))

(defn- helmreleases
  [context]
  (kubectl/namespaces-names (kubectl/get-all context flux/helmrelease-type)))

(defn read-comparison
  "What the release of helmrelease rendered and how its live objects
   compare, read now: {:namespace <where its objects live> :documents
   :compared}, or {:problem why} for a manifest that does not parse.
   Throws a read that did not answer when Helm's manifest could not be
   read, so the change refuses instead of finding nothing to replace."
  [context helmrelease]
  (let [{:keys [manifest unread]} (drift/read-manifest context (flux/storage-namespace helmrelease)
                                                       (flux/release-name helmrelease))]
    (when unread (throw (result/unread-exception unread)))
    (let [namespace (flux/release-namespace helmrelease)
          {:keys [documents problem]} (retire/manifest-documents manifest)]
      (if problem
        {:problem (str "the manifest Helm stored is unusable: " problem)}
        {:namespace namespace
         :documents documents
         :compared (drift/compare-release context namespace documents)}))))

(defn differing
  "Pure: the compared objects that differ from what was rendered."
  [compared]
  (filterv #(= :differs (:state %)) compared))

(defn problems
  "Pure: why the comparison must not lead to a replace, as lines; empty
   when it may."
  [{:keys [problem compared]}]
  (cond
    problem [problem]
    (empty? compared) ["the manifest holds no object"]
    :else
    (vec (concat
          (for [{:keys [claim state why]} compared
                :when (#{:unread :unchecked} state)]
            (format "%s could not be compared: %s" (retire/describe-claim claim) why))
          (for [{:keys [claim state]} compared
                :when (= :missing state)]
            (format "%s is rendered but not live, and a replace only rewrites an object that exists"
                    (retire/describe-claim claim)))
          (when (and (every? #(#{:matches :differs} (:state %)) compared)
                     (empty? (differing compared)))
            ["every object matches what the release rendered, so there is nothing to replace"])))))

(defn rights-refusal
  "Why the user may not replace every differing object, or nil. A check
   that did not answer counts as missing."
  [context {:keys [namespace compared]}]
  (let [denied (for [{:keys [claim]} (differing compared)
                     :let [type (retire/claim-type claim)
                           ns (or (:namespace claim) namespace)]
                     :when (seq (kubectl/missing-rights context ns [["update" type]]))]
                 (format "you may not update %s %s in namespace %s, which replacing it needs"
                         type (:name claim) ns))]
    (when (seq denied) (str/join "; " denied))))

(defn item
  "Pure: the confirmation line of one object to replace, naming the fields
   that differ."
  [{:keys [claim differences]}]
  (format "replace %s with what the release rendered - differs in %s"
          (retire/describe-claim claim)
          (str/join ", " (map (comp drift/path-text :path) differences))))

(defn replace-effects
  "The kubectl replace of every differing object with its replacement."
  [context compared]
  (vec (for [{:keys [doc live]} (differing compared)]
         (effect/kubectl-stdin context (json/write-string (drift/replacement doc live)) "replace" "-f" "-"))))

(defn matches-check
  "The post-check that every object of documents matches what is live,
   compared again on every attempt. An object whose read did not answer
   is never a match."
  [context target namespace documents]
  {:description (format "every object HelmRelease %s rendered matches what is live" target)
   :timeout 120 :interval 10
   :check #(= :matches (drift/verdict (drift/compare-release context namespace documents)))})

(def selection
  {:mode :namespaced :label "HelmRelease" :namespace-flag :namespace :name-flag :name
   :candidates helmreleases})

(mutation/book
 {:description "Replaces the live objects of a HelmRelease that differ from what it rendered"
  :options (select/options selection)
  :prerequisites {:installed-tools ["kubectl" "helm" "fzf"]
                  :cluster-capabilities [:flux]
                  :kubectl-can-get [flux/helmrelease-type]}
  :select selection
  :confirm {:action "replace the live objects that differ from what the release rendered" :destructive? true}
  :subject {:type flux/helmrelease-type}
  :reads {:comparison (fn [{:keys [context object]}]
                        (when object (read-comparison context object)))}
  :refusal (fn [{:keys [context target object comparison]}]
             (or (flux/helmrelease-refusal target object)
                 (not-empty (str/join "; " (problems comparison)))
                 (rights-refusal context comparison)))
  :done true
  :items (fn [{:keys [comparison]}]
           (let [objects (differing (:compared comparison))]
             (if (seq objects)
               (mapv item objects)
               ["replace the live objects that differ from what the release rendered"])))
  :announce (fn [{:keys [target comparison]}]
              (format "Replace the objects of HelmRelease %s that differ from what it rendered: %s" target
                      (str/join ", " (map (comp retire/describe-claim :claim) (differing (:compared comparison))))))
  :effect (fn [{:keys [context comparison]}]
            (let [effects (replace-effects context (:compared comparison))]
              (if (seq effects)
                (apply effect/plan effects)
                [[:note "nothing to replace"]])))
  :verify (fn [{:keys [context target comparison]}]
            (if (seq (:documents comparison))
              [(matches-check context target (:namespace comparison) (:documents comparison))]
              []))})
