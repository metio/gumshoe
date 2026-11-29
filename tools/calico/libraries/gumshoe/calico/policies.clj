;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns gumshoe.calico.policies
  "Which API group's NetworkPolicies a namespace carries: the native
   networking.k8s.io ones and Calico's projectcalico.org/v3 ones, each group
   reported apart. A namespace in transition from one to the other can hold
   both at once, and both enforce side by side.

   Each group is read with one list across every namespace (or in one
   namespace), with its version named in the request, so the Calico read
   asks for projectcalico.org/v3 and nothing else. Calico's v1 CRD group is
   its internal storage representation and is never read.

   A group whose read did not answer is kept apart from one that answered
   with no policies: per namespace a group is
     {:state :present :names [..]}   policies of that group exist
     {:state :absent  :names []}     the read answered: none (:unserved true
                                     when the cluster does not serve the
                                     group's type at all)
     {:state :unread  :reason \"why\"} nothing is known
   and no judgement here reads :unread as an empty group.

   Collection (read-groups) is apart from judgement (by-namespace, unread,
   mixed?, rows), which is pure over gumshoe.reads results."
  (:require [clojure.string :as str]
            [gumshoe.kubectl :as kubectl]
            [gumshoe.reads :as reads]))

(def groups
  "The two API groups a namespace's NetworkPolicies come from, in report
   order: :key names the group in the reading, :label is the group and
   version an operator reads, :type the versioned type the list requests and
   :served-as the grouped type whose discovery confirms the group unserved."
  [{:key :native
    :label "networking.k8s.io"
    :type "networkpolicies.v1.networking.k8s.io"
    :served-as "networkpolicies.networking.k8s.io"}
   {:key :calico
    :label "projectcalico.org/v3"
    :type "networkpolicies.v3.projectcalico.org"
    :served-as "networkpolicies.projectcalico.org"}])

(def group-keys
  "The keys of groups, in report order."
  (mapv :key groups))

(defn- label-of
  "The label of the group named key."
  [key]
  (:label (first (filter #(= key (:key %)) groups))))

;; ---------------------------------------------------------------------------
;; collection

(defn read-group
  "Lists the NetworkPolicies of one entry of groups, in namespace or in
   every namespace for :all, as a gumshoe.reads list result. The request
   names the group's version (`kubectl get networkpolicies.v3.projectcalico.org`),
   so no other version is read. A type the server does not know is :absent
   with :unserved true only when discovery of the grouped type confirms it,
   and :unread otherwise, as gumshoe.reads/listing judges it."
  [context namespace {:keys [type served-as]}]
  (let [ref {:type type :namespace namespace}
        answer (apply kubectl/get-answer context
                      (concat [type]
                              (if (= :all namespace)
                                ["--all-namespaces"]
                                [(str "--namespace=" namespace)])
                              ["--output=json"]))]
    (reads/classify-list ref answer #(kubectl/type-unserved? context served-as))))

(defn read-groups
  "Both groups' list results, as {:native result :calico result}, read in
   namespace or in every namespace for :all. Never throws for a read that
   did not answer."
  [context namespace]
  (into {} (map (fn [g] [(:key g) (read-group context namespace g)])) groups))

;; ---------------------------------------------------------------------------
;; judgement

(defn- group-in
  "The state of one group's result in namespace: its sorted policy names
   there, or why it is unknown."
  [result namespace]
  (if (reads/unread? result)
    {:state :unread :reason (or (:reason result) "the read did not answer")}
    (let [names (->> (reads/items! result)
                     (filter #(= namespace (kubectl/namespace-of %)))
                     (keep kubectl/name-of)
                     distinct sort vec)]
      (cond-> {:state (if (seq names) :present :absent) :names names}
        (:unserved result) (assoc :unserved true)))))

(defn by-namespace
  "Pure: the reading per namespace, {namespace {:native group :calico
   group}}, from read-groups' results. The namespaces are those named, or,
   when namespaces is nil, every namespace an answered read holds a policy
   in. A group whose read did not answer is :unread in every namespace,
   never an empty group."
  [results namespaces]
  (let [names (or (seq namespaces)
                  (->> (vals results)
                       (remove reads/unread?)
                       (mapcat reads/items!)
                       (keep kubectl/namespace-of)
                       distinct))]
    (into (sorted-map)
          (map (fn [ns] [ns (into {} (map (fn [k] [k (group-in (get results k) ns)])) group-keys)]))
          names)))

(defn unread
  "Pure: the labels of the groups of one namespace's reading that could not
   be read, in report order."
  [reading]
  (vec (for [k group-keys :when (= :unread (:state (get reading k)))] (label-of k))))

(defn mixed?
  "Pure: whether both groups carry policies in one namespace's reading."
  [reading]
  (every? #(= :present (:state (get reading %))) group-keys))

(defn- cell
  "How one group of a reading prints in a table."
  [{:keys [state names unserved]}]
  (case state
    :unread "(unread)"
    :absent (if unserved "(not served)" "-")
    (str/join ", " names)))

(defn rows
  "Pure: one row per namespace of a by-namespace reading, for the report:
   {:namespace :native :calico}, each group as by-namespace gives it."
  [reading]
  (vec (for [[ns groups-of] reading] (assoc groups-of :namespace ns))))

(defn table-columns
  "The columns of the text table over rows."
  []
  (into [["NAMESPACE" :namespace]]
        (map (fn [{:keys [key label]}] [(str/upper-case label) #(cell (get % key))]))
        groups))
