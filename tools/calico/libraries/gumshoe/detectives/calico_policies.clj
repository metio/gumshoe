;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns gumshoe.detectives.calico-policies
  "The detective over gumshoe.calico.policies: per namespace, which API
   group's NetworkPolicies it carries, and each group whose read did not
   answer named on its own. It reports what is there and judges no
   namespace's mix as wrong, because which group a namespace should end in
   is the estate's decision."
  (:require [clojure.string :as str]
            [gumshoe.calico.policies :as policies]
            [gumshoe.evidence :as evidence]))

(def group-reads
  "The evidence keys holding each group's list result, in report order."
  (mapv :label policies/groups))

(defn evidence-of
  "The evidence map for read-groups' results and the namespaces asked for
   (nil for every namespace)."
  [results namespaces]
  (assoc (into {} (map (fn [{:keys [key label]}] [label (get results key)])) policies/groups)
         "namespaces" namespaces))

(defn reading-of
  "The by-namespace reading the evidence holds."
  [evidence]
  (policies/by-namespace (into {} (map (fn [{:keys [key label]}] [key (get evidence label)])) policies/groups)
                         (get evidence "namespaces")))

(defn- describe-group
  "How one group of a namespace's reading reads in a summary."
  [label {:keys [state names unserved]}]
  (case state
    :unread (format "%s unread" label)
    :absent (format "no %s%s" label (if unserved " (not served)" ""))
    (format "%d %s" (count names) label)))

(defn- namespace-finding
  "The info finding for one namespace's reading."
  [ns reading]
  {:severity :info
   :component (str "Namespace " ns)
   :summary (str "NetworkPolicies: "
                 (str/join ", " (map (fn [{:keys [key label]}] (describe-group label (get reading key)))
                                     policies/groups))
                 (when (policies/mixed? reading) " - both groups enforce side by side"))
   :hint (str/join "; " (for [{:keys [key label]} policies/groups
                              :let [names (:names (get reading key))]
                              :when (seq names)]
                          (str label ": " (str/join ", " names))))})

(defn- unread-finding
  "The critical finding for a group whose read did not answer: the report
   is incomplete, so the run must not exit as a clean one. A group the
   cluster confirmably does not serve answered, and gets none."
  [label result]
  {:severity :critical
   :component label
   :summary (format "the %s NetworkPolicies could not be read, so no namespace's %s policies are known" label label)
   :hint (or (:reason result) "the read did not answer")
   :reports-unread true})

(defn detect-policy-groups
  "Pure over the evidence: one critical finding per group whose read did
   not answer, then one info finding per namespace naming what each group
   holds there."
  [evidence]
  (concat
   (for [label group-reads
         :let [result (get evidence label)]
         :when (evidence/missing? result)]
     (unread-finding label result))
   (when (evidence/consulted? evidence group-reads)
     (for [[ns reading] (reading-of evidence)]
       (namespace-finding ns reading)))))

(def detectives
  [{:name "calico-policy-groups"
    :description "per namespace, the NetworkPolicies of networking.k8s.io and of projectcalico.org/v3, each group apart"
    :consults group-reads
    :detect detect-policy-groups}])
