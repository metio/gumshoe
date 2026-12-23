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

   A field that holds a resource quantity (resources requests and limits,
   a ResourceQuota's hard, a LimitRange's bounds, a sizeLimit) compares by
   its exact amount, so a rendered 1024Mi matches a live 1Gi; every other
   string compares as written. Each object is read at the version the
   manifest renders it at, so its apiVersion and field shape match.

   Collection (read-live) is apart from judgement (differences,
   compare-object, verdict), which is pure."
  (:require [clojure.string :as str]
            [gumshoe.quantity :as quantity]
            [gumshoe.reads :as reads]
            [gumshoe.tools.flux-retire :as retire])
  (:import (java.nio.charset StandardCharsets)
           (java.util Base64)))

(defn- blank-value?
  "Whether a rendered value says nothing the live object must carry: nil,
   or an empty map or list, which the API server drops on write."
  [x]
  (or (nil? x) (and (coll? x) (empty? x))))

(def ^:private quantity-parents
  "The keys whose values are maps of resource quantities."
  #{:requests :limits :hard :overhead :capacity :allocatable
    :max :min :default :defaultRequest :maxLimitRequestRatio})

(defn- quantity-path?
  "Whether the leaf at path holds a resource quantity: its key is
   sizeLimit, or the key before it names a map of quantities. Restricting
   the comparison by amount to these paths keeps ConfigMap data, labels or
   env values such as 1k and 1000 apart."
  [path]
  (let [n (count path)]
    (or (= :sizeLimit (peek path))
        (and (< 1 n) (contains? quantity-parents (nth path (- n 2)))))))

(defn- same-scalar?
  "Whether a rendered scalar and a live one at path are the same value:
   numbers by value (YAML and JSON may read 1 and 1.0 apart), a quantity
   by its exact amount, everything else by =."
  [path rendered live]
  (cond
    (and (number? rendered) (number? live)) (== rendered live)
    (= rendered live) true
    (quantity-path? path) (quantity/same-amount? rendered live)
    :else false))

(defn differences
  "Pure: where live differs from rendered, over the fields rendered sets,
   as [{:path [key-or-index ..] :rendered value :live value}] in document
   order. A map compares each key rendered names; a list compares its
   length and each element in turn; anything else compares as a value. A
   rendered nil or empty collection matches a live one that is absent or
   empty, since the API server does not keep them. A quantity compares
   by its exact amount where the field holds one (see quantity-path?)."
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

     (same-scalar? path rendered live) []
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
   result of its live object, as {:claim :state} with :differences when it
   :differs and :why when it was not compared (see the namespace doc)."
  [doc result]
  (let [claim (retire/document-claim doc)]
    (reads/on-state result
                    {:present (fn [r]
                                (let [diffs (differences (rendered-object doc) (reads/object! r))]
                                  (if (seq diffs)
                                    {:claim claim :state :differs :differences diffs}
                                    {:claim claim :state :matches})))
                     :absent (fn [r]
                               (if (:unserved r)
                                 {:claim claim :state :unchecked
                                  :why (format "the cluster does not serve %s" (retire/claim-type claim))}
                                 {:claim claim :state :missing}))
                     :unread (fn [r]
                               {:claim claim :state :unread
                                :why (or (:reason r) "the read did not answer")})})))

(defn- version-of
  "The version of an apiVersion: the part after the group, or the whole
   value for the core group; nil when blank."
  [api-version]
  (some-> api-version str (str/split #"/") last str/trim not-empty))

(defn read-live
  "The gumshoe.reads result of the live object a manifest document names,
   read now at the version the document renders (see
   gumshoe.tools.flux-retire/read-claimed). A versioned read that did not
   answer is read again without the version: kubectl never confirms a
   versioned type unserved, so an unserved type stays unchecked, and a
   version the cluster stopped serving is read at the preferred one, where
   the apiVersion differs."
  [context release-namespace doc]
  (let [claim (retire/document-claim doc)
        version (version-of (:apiVersion doc))
        versioned (when version (retire/read-claimed context release-namespace claim version))]
    (if (or (nil? versioned) (reads/unread? versioned))
      (retire/read-claimed context release-namespace claim)
      versioned)))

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
