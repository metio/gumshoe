;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns gumshoe.tools.flux-drift
  "Whether the live objects of a HelmRelease match what its stored manifest
   renders, object by object.

   Every object of the manifest is read live and compared field by field
   over the fields the manifest sets: a field the cluster adds (a default,
   a status, managedFields) is not a difference, a field the manifest sets
   to another value or that the live object lacks is. Each object ends in
   one state:

     :matches    read, and every field the manifest sets has its value
     :differs    read, and some field does not; :differences names them
     :missing    the cluster answered that the object does not exist
     :unread     the read did not answer
     :unchecked  it could not be compared: the cluster does not serve its
                 kind, or the read answered something else than the object

   Only a release whose every object :matches matches. An object that was
   not compared is never counted as matching, so a comparison that could
   not finish says so instead of reporting no differences.

   replacement builds the object that rewrites a differing live object
   with what the manifest renders.

   Collection (read-live, compare-release) is apart from judgement
   (differences, compare-object, verdict, replacement), which is pure."
  (:require [clojure.string :as str]
            [gumshoe.reads :as reads]
            [gumshoe.shell :as shell]
            [gumshoe.tools.flux-retire :as retire])
  (:import (java.nio.charset StandardCharsets)
           (java.util Base64)))

(defn- blank-value?
  "Whether a rendered value says nothing the live object must carry: nil,
   or an empty map or list, which the API server drops on write."
  [x]
  (or (nil? x) (and (coll? x) (empty? x))))

(defn- same-scalar?
  "Whether a rendered scalar and a live one are the same value: numbers by
   value (YAML and JSON may read 1 and 1.0 apart), everything else by =."
  [rendered live]
  (if (and (number? rendered) (number? live))
    (== rendered live)
    (= rendered live)))

(defn differences
  "Pure: where live differs from rendered, over the fields rendered sets,
   as [{:path [key-or-index ..] :rendered value :live value}] in document
   order. A map compares each key rendered names; a list compares its
   length and each element in turn; anything else compares as a value. A
   rendered nil or empty collection matches a live one that is absent or
   empty, since the API server does not keep them."
  ([rendered live] (differences [] rendered live))
  ([path rendered live]
   (cond
     (blank-value? rendered)
     (if (blank-value? live) [] [{:path path :rendered rendered :live live}])

     (map? rendered)
     (if (map? live)
       (vec (mapcat (fn [[k v]] (differences (conj path k) v (get live k))) rendered))
       [{:path path :rendered rendered :live live}])

     (sequential? rendered)
     (if (and (sequential? live) (= (count rendered) (count live)))
       (vec (mapcat (fn [i r l] (differences (conj path i) r l)) (range) rendered live))
       [{:path path :rendered rendered :live live}])

     (same-scalar? rendered live) []
     :else [{:path path :rendered rendered :live live}])))

(defn- base64
  [^String s]
  (.encodeToString (Base64/getEncoder) (.getBytes s StandardCharsets/UTF_8)))

(defn rendered-object
  "Pure: the fields of a manifest document the live object is compared
   against. A Secret's stringData is written into data base64-encoded, as
   the API server stores it, since the live Secret has no stringData."
  [doc]
  (if (and (= "Secret" (:kind doc)) (= "v1" (:apiVersion doc)) (map? (:stringData doc)))
    (-> doc
        (dissoc :stringData)
        (update :data merge (into {} (for [[k v] (:stringData doc)] [k (base64 (str v))]))))
    doc))

(defn- key-text
  "A map key as a path shows it, a keyword's namespace kept
   (app.kubernetes.io/name)."
  [k]
  (if (keyword? k) (subs (str k) 1) (str k)))

(defn path-text
  "A path of differences as text: spec.parentRefs[0].sectionName."
  [path]
  (str/join (map-indexed (fn [i k]
                           (cond
                             (number? k) (str "[" k "]")
                             (zero? i) (key-text k)
                             :else (str "." (key-text k))))
                         path)))

(defn compare-object
  "Pure: the state of one manifest document against the gumshoe.reads
   result of its live object, as {:claim :state} with :differences, the
   document as :doc and the live object as :live when it :differs, and :why
   when it was not compared (see the namespace doc)."
  [doc result]
  (let [claim (retire/document-claim doc)]
    (reads/on-state result
                    {:present (fn [r]
                                (let [live (reads/object! r)
                                      diffs (differences (rendered-object doc) live)]
                                  (if (seq diffs)
                                    {:claim claim :state :differs :differences diffs :doc doc :live live}
                                    {:claim claim :state :matches})))
                     :absent (fn [r]
                               (if (:unserved r)
                                 {:claim claim :state :unchecked
                                  :why (format "the cluster does not serve %s" (retire/claim-type claim))}
                                 {:claim claim :state :missing}))
                     :unread (fn [r]
                               {:claim claim :state :unread
                                :why (or (:reason r) "the read did not answer")})})))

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

(defn read-live
  "The gumshoe.reads result of the live object a manifest document names,
   read now (see gumshoe.tools.flux-retire/read-claimed)."
  [context release-namespace doc]
  (retire/read-claimed context release-namespace (retire/document-claim doc)))

(defn compare-release
  "The comparison of every document of the manifest against its live
   object, read now, in manifest order."
  [context release-namespace documents]
  (mapv #(compare-object % (read-live context release-namespace %)) documents))

(defn verdict
  "Pure: the verdict over the compared objects: :matches only when there is
   at least one and every one :matches; :not-compared when any was :unread
   or :unchecked, since then nothing says the rest is all that differs;
   :differs otherwise."
  [compared]
  (cond
    (some #(#{:unread :unchecked} (:state %)) compared) :not-compared
    (and (seq compared) (every? #(= :matches (:state %)) compared)) :matches
    (empty? compared) :not-compared
    :else :differs))

(defn- shown-value
  "A value as a difference line shows it: a Secret's values are never
   shown, and a long one is cut short."
  [claim x]
  (if (= "Secret" (:kind claim))
    "(hidden)"
    (let [s (pr-str x)]
      (if (< 120 (count s)) (str (subs s 0 117) "...") s))))

(defn lines
  "Pure: the lines reporting compared objects: one per object that does
   not match, each difference indented under it."
  [compared]
  (vec (mapcat (fn [{:keys [claim state differences why]}]
                 (let [what (retire/describe-claim claim)]
                   (case state
                     :matches []
                     :missing [(format "%s: rendered, but not live" what)]
                     :unread [(format "%s: NOT compared - %s" what why)]
                     :unchecked [(format "%s: NOT compared - %s" what why)]
                     :differs (cons (format "%s differs:" what)
                                    (for [{:keys [path rendered live]} differences]
                                      (format "  %s: rendered %s, live %s" (path-text path)
                                              (shown-value claim rendered) (shown-value claim live)))))))
               compared)))

(defn replacement
  "Pure: the object that replaces live with what doc renders. Everything
   but the metadata comes from the rendered document, so a field the
   manifest sets is written as rendered and one it does not set is left to
   the API server's defaults. The metadata keeps the live object's
   identity (name, namespace, uid and resourceVersion, so a replace of an
   object changed meanwhile fails rather than overwrite it), its owner
   references and finalizers, and its labels and annotations with the
   rendered ones over them, so the ownership Helm stamps at apply time
   stays."
  [doc live]
  (let [rendered (dissoc (rendered-object doc) :status)
        lm (:metadata live)
        rm (:metadata rendered)
        labels (merge (:labels lm) (:labels rm))
        annotations (merge (:annotations lm) (:annotations rm))]
    (assoc rendered :metadata
           (cond-> (merge (dissoc rm :labels :annotations :namespace :name)
                          (select-keys lm [:name :namespace :uid :resourceVersion :ownerReferences :finalizers]))
             (seq labels) (assoc :labels labels)
             (seq annotations) (assoc :annotations annotations)))))
