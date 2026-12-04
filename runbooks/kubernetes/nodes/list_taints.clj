;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns runbooks.kubernetes.nodes.list-taints
  "Shows the taints of a single node."
  (:require [gumshoe.kube-context :as kube-context]
            [gumshoe.kubectl :as kubectl]
            [gumshoe.runbook :as runbook]
            [gumshoe.select :as select]
            [gumshoe.stdout :as stdout]))

(def node-select
  "The node to inspect. Its candidates come from the run's one read of the
   nodes, so the action adds them."
  {:mode :one :label "Node" :flag :node
   :empty-message "the cluster has no nodes"
   :on-empty :fail})

(def options
  (select/options node-select {:node {:desc "The node to inspect - interactive selection when omitted"}}))

(def prerequisites
  {:installed-tools ["kubectl" "fzf"]
   :cluster-capabilities []
   :kubectl-can-get ["nodes"]})

(defn- list-taints
  [opts _ctx]
  (let [context (kube-context/current-context)
        nodes (delay (kubectl/get-all context "nodes"))
        node-name (select/pick (assoc node-select :candidates (fn [_] (kubectl/names-of @nodes)))
                               opts context)]
    (if (nil? node-name)
      false
      (let [taints (kubectl/taints-of (kubectl/find-item @nodes node-name))]
        (if (empty? taints)
          (stdout/ok (format "node %s has no taints" node-name))
          (doseq [taint taints]
            (println taint)))
        true))))

(runbook/execute!
 {:description "Shows the taints of a single node"
  :options options
  :prerequisites prerequisites
  :announce? false
  :action list-taints})
