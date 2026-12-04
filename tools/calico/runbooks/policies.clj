;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns runbooks.calico.policies
  "Reports, per namespace, the NetworkPolicy names of each API group apart:
   native networking.k8s.io and Calico's projectcalico.org/v3. A group whose
   read did not answer is reported as unread, never as empty. Read-only."
  (:require [gumshoe.calico.policies :as policies]
            [gumshoe.detective :as detective]
            [gumshoe.detectives.calico-policies :as calico-policies]
            [gumshoe.kube-context :as kube-context]
            [gumshoe.stdout :as stdout]))

(def options
  {:namespace {:desc "The namespace to report on; every namespace holding a policy when omitted"
               :alias :n
               :coerce :string}})

(defn- collect
  "Both groups' policies, read in the namespace asked for or in every
   namespace, shown as a table in a text run."
  [{:keys [namespace output]}]
  (let [results (policies/read-groups (kube-context/current-context) (or namespace :all))
        evidence (calico-policies/evidence-of results (when namespace [namespace]))]
    (when (= "text" (or output "text"))
      (let [rows (policies/rows (calico-policies/reading-of evidence))]
        (stdout/print-section (format "NetworkPolicies per API group (%d namespaces)" (count rows)))
        (stdout/print-table (policies/table-columns) rows)))
    evidence))

(detective/book
 {:description "Reports each namespace's NetworkPolicies per API group: networking.k8s.io and projectcalico.org/v3"
  :options options
  :prerequisites {:installed-tools ["kubectl"]
                  :kubectl-can-get ["networkpolicies.networking.k8s.io"]
                  :kubectl-can-get-if-served ["networkpolicies.projectcalico.org"]}
  :detectives calico-policies/detectives
  :when-to-run "Reach for this to see which namespaces carry native NetworkPolicies, Calico ones, or both, for example during a move from one to the other."
  :collect collect
  :extra (fn [evidence] {:namespaces (policies/rows (calico-policies/reading-of evidence))})})
