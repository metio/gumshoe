;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns gumshoe.touches
  "The fixed objects a change declares its effect patches or deletes, as
   data, and the permission checklist that follows from them.

   A change spec declares them under :touches, one list of refs per verb:

     :touches {:patch  [{:type \"persistentvolumeclaims\" :name \"data\"}
                        {:type \"queues.rabbitmq.com\" :name \"events\" :if-served true}]
               :delete [{:type \"configmaps\" :namespace \"shop\" :name \"legacy\"}]}

   A ref is the {:type :namespace :name} map gumshoe.testing.plan
   identifies the objects of an effect by, so the declaration and what a
   test reads off the effect plan are the same data. :type is the resource
   type as kubectl and RBAC take it (a plural, or plural.group), :name the
   object's name, and :namespace, when given, its namespace; a ref without
   one stands for the object of that name in whatever namespace the change
   acts on. A ref marked :if-served true names a type only some clusters
   serve (a CRD), which the change acts on where it exists.

   :patch covers every write the API server receives as a PATCH: kubectl
   patch, annotate and label, and the merge patches gumshoe's step
   libraries build. :delete covers kubectl delete.

   prerequisites derives the kubectl-can-* checklist from a declaration:
   the type of every :patch ref under :kubectl-can-patch and of every
   :delete ref under :kubectl-can-delete, or under
   :kubectl-can-patch-if-served and :kubectl-can-delete-if-served for a
   ref marked :if-served. gumshoe.change/normalize joins it into the
   spec's :prerequisites, so a spec never restates the types its
   declaration names, and gumshoe.testing.plan/check fails a test whose
   effect plan patches or deletes an object the declaration leaves out."
  (:require [clojure.string :as str]
            [gumshoe.prerequisites :as prereqs]))

(def verbs
  "The verbs a declaration lists refs under, each with the permission
   prerequisite a ref needs, unconditionally and where the cluster serves
   its type (a ref marked :if-served)."
  {:patch {:always :kubectl-can-patch :if-served :kubectl-can-patch-if-served}
   :delete {:always :kubectl-can-delete :if-served :kubectl-can-delete-if-served}})

(def ^:private ref-keys #{:type :namespace :name :if-served})

(defn- word?
  "Whether x is a non-blank string without whitespace."
  [x]
  (and (string? x) (not (str/blank? x)) (not (re-find #"\s" x))))

(defn- ref-problems
  "Why ref, the ref at index i of the list under verb, is not one a
   declaration takes, as messages."
  [verb i ref]
  (let [at (format ":touches %s %d" verb i)]
    (if-not (map? ref)
      [(format "%s is %s, not a ref {:type .. :name ..}" at (pr-str ref))]
      (remove nil?
              [(when-let [unknown (seq (remove ref-keys (keys ref)))]
                 (format "%s names %s, and a ref takes only %s"
                         at (str/join ", " (map pr-str (sort-by str unknown)))
                         (str/join ", " (map pr-str (sort ref-keys)))))
               (when-not (word? (:type ref))
                 (format "%s has :type %s, and a ref names its resource type as a string (\"secrets\", \"queues.rabbitmq.com\")"
                         at (pr-str (:type ref))))
               (when-not (word? (:name ref))
                 (format "%s has :name %s, and a ref names a fixed object by a non-blank string"
                         at (pr-str (:name ref))))
               (when (and (contains? ref :namespace) (not (word? (:namespace ref))))
                 (format "%s has :namespace %s - name it as a non-blank string, or leave it out for the namespace the change acts on"
                         at (pr-str (:namespace ref))))
               (when (and (contains? ref :if-served) (not (boolean? (:if-served ref))))
                 (format "%s has :if-served %s, not true or false" at (pr-str (:if-served ref))))]))))

(defn problems
  "Pure: why touches is not a declaration :touches takes, as messages; empty
   for a valid one and for nil. A declaration is a map from a key of verbs
   to a vector or list of refs, each a map of a :type and a :name, with an
   optional :namespace and :if-served."
  [touches]
  (cond
    (nil? touches) []

    (not (map? touches))
    [(format ":touches is %s, not a map of %s to the refs the effect acts on"
             (pr-str touches) (str/join " and " (map pr-str (sort (keys verbs)))))]

    :else
    (vec (mapcat (fn [[verb refs]]
                   (cond
                     (not (contains? verbs verb))
                     [(format ":touches names the verb %s, and a declaration lists refs under %s"
                              (pr-str verb) (str/join " or " (map pr-str (sort (keys verbs)))))]

                     (not (sequential? refs))
                     [(format ":touches %s is %s, not a vector of refs" verb (pr-str refs))]

                     :else
                     (mapcat (fn [i ref] (ref-problems verb i ref)) (range) refs)))
                 (sort-by (comp str key) touches)))))

(defn permission-key
  "The permission prerequisite ref needs to be acted on with verb (a key of
   verbs)."
  [verb ref]
  (get-in verbs [verb (if (true? (:if-served ref)) :if-served :always)]))

(defn prerequisites
  "Pure: the kubectl-can-* prerequisites a valid declaration needs, each
   type once in the order the declaration first names it, as a map
   gumshoe.prerequisites/union joins; empty for nil."
  [touches]
  (reduce (fn [acc [verb refs]]
            (reduce (fn [acc ref]
                      (update acc (permission-key verb ref)
                              #(if (some #{(:type ref)} %) % (conj (or % []) (:type ref)))))
                    acc refs))
          {}
          (sort-by (comp str key) touches)))

(defn checklist
  "Pure: the prerequisites of spec joined with those its :touches needs:
   what a run of spec checks before it acts. spec's own :prerequisites when
   it declares no :touches, or one problems refuses, which
   gumshoe.change/normalize refuses before anything runs."
  [{:keys [touches] :as spec}]
  (if (and (seq touches) (empty? (problems touches)))
    (prereqs/union (:prerequisites spec) (prerequisites touches))
    (:prerequisites spec)))

(defn join
  "Pure: two declarations as one, each verb's refs in order, each ref once."
  [a b]
  (merge-with (fn [x y] (vec (distinct (concat x y)))) a b))

(defn plural
  "Pure: the plural of a resource type as kubectl takes it, lower-cased:
   \"queues\" for \"queues.rabbitmq.com\" and for \"Queues\", \"deployments\"
   for \"deployments/scale\". kubectl and RBAC resolve a plural and its
   plural.group to one type, so two spellings of one type share it."
  [type]
  (str/lower-case (first (str/split (str type) #"[./]" 2))))

(defn declares?
  "Pure: whether touches lists, under verb, a ref for the object ref names:
   the same name, a type of the same plural, and, when the declared ref
   names a namespace, the same namespace. A declared ref without a
   namespace stands for its object in any namespace the change acts on."
  [touches verb ref]
  (boolean
   (some (fn [declared]
           (and (= (:name declared) (:name ref))
                (= (plural (:type declared)) (plural (:type ref)))
                (or (nil? (:namespace declared)) (= (:namespace declared) (:namespace ref)))))
         (get touches verb))))

(defn- type-parts
  "A resource type as [plural group subresource], the group and
   subresource nil where the type names none: \"queues.rabbitmq.com\" is
   [\"queues\" \"rabbitmq.com\" nil], \"deployments/scale\" is
   [\"deployments\" nil \"scale\"]."
  [type]
  (let [[resource sub] (str/split (str type) #"/" 2)
        [plural group] (str/split resource #"\." 2)]
    [(str/lower-case plural) group sub]))

(defn same-type?
  "Pure: whether a checklist entry names the resource type declared: the
   same plural and subresource, and the same group or no group on one of
   the two, since kubectl and RBAC resolve a plural and its plural.group to
   one type. Two different groups are two types, and RBAC authorises a
   subresource apart from its resource."
  [entry declared]
  (let [[p1 g1 s1] (type-parts entry)
        [p2 g2 s2] (type-parts declared)]
    (and (= p1 p2) (= s1 s2) (or (= g1 g2) (nil? g1) (nil? g2)))))

(defn covers?
  "Pure: whether checklist, a :prerequisites map, lets the change act with
   verb on ref: the permission key ref needs (see permission-key) names its
   type, or, for a ref marked :if-served, the unconditional key does, which
   asks more of the role than the -if-served one."
  [checklist verb ref]
  (let [permission-keys (distinct [(permission-key verb ref) (get-in verbs [verb :always])])]
    (boolean (some (fn [k] (some #(same-type? % (:type ref)) (get checklist k))) permission-keys))))

(defn uncovered
  "Pure: the refs of a declaration checklist does not cover (see covers?),
   as {:verb :ref}, in declaration order."
  [touches checklist]
  (vec (for [[verb refs] (sort-by (comp str key) touches)
             ref refs
             :when (not (covers? checklist verb ref))]
         {:verb verb :ref ref})))

