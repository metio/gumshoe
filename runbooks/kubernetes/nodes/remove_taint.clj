;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns runbooks.kubernetes.nodes.remove-taint
  "Removes a single taint from a single node. Two-step selection (node, then
   one of its taints) keeps this hand-written, but the mutation is an :effect
   plan, so it dry-runs and its plan is tested. The taints the node lifecycle
   controller owns are never offered, and one named with --taint is refused
   with what removes it for good (see gumshoe.taints)."
  (:require [gumshoe.effect :as effect]
            [gumshoe.flow :as flow]
            [gumshoe.interact :as interact]
            [gumshoe.kube-context :as kube-context]
            [gumshoe.kubectl :as kubectl]
            [gumshoe.announce :as announce]
            [gumshoe.runbook :as runbook]
            [gumshoe.stdout :as stdout]
            [gumshoe.taints :as taints]
            [gumshoe.verify :as verify]))

(def options
  {:node {:desc "The node to remove a taint from - interactive selection when omitted"
          :alias :n
          :coerce :string}
   :taint {:desc "The taint to remove (key[=value]:effect) - interactive selection when omitted"
           :alias :t
           :coerce :string}})

(def prerequisites
  {:installed-tools ["kubectl" "fzf"]
   :cluster-capabilities []
   :kubectl-can-get ["nodes"]
   :kubectl-can-patch ["nodes"]})

(defn remove-taint-effect
  "The plan that removes a taint - kubectl removes by 'key:effect-'."
  [context node taint]
  (effect/plan (effect/kubectl context "taint" "nodes" node
                               (str (kubectl/taint-removal-spec taint) "-"))))

(defn gone-check
  [context node taint]
  {:description (format "node %s no longer carries taint %s" node taint)
   :check (fn [] (verify/object-holds? (kubectl/get-cluster-resource context "nodes" node)
                                       #(not-any? #{taint} (kubectl/taints-of %))))})

(defn- remove-taint
  [opts {:keys [announcement-data]}]
  (let [context (kube-context/current-context)
        cluster (kube-context/current-cluster)
        {nodes :doc :keys [unread]} (kubectl/read-all context "nodes")
        named-remedy (taints/remedy (:taint opts))
        tainted (taints/nodes-with-removable-taints nodes)
        node (when-not (or unread named-remedy) (interact/choose-one "Node" tainted (:node opts)))
        taint (when node
                (interact/choose-one "Taint" (taints/removable (kubectl/find-item nodes node)) (:taint opts)))]
    (cond
      unread
      (do (stdout/error (str "could not read the nodes of the cluster - " unread)) false)

      named-remedy
      (do (stdout/error (str "refusing: " named-remedy)) false)

      (empty? tainted)
      (let [owned (for [node-name (kubectl/nodes-with-taints nodes)
                        taint (kubectl/taints-of (kubectl/find-item nodes node-name))]
                    (format "%s: %s" node-name (taints/remedy taint)))]
        (if (seq owned)
          (do (stdout/ok "no node carries a taint that can be removed by hand")
              (doseq [line owned] (stdout/err-println (str "  " line)))
              true)
          (do (stdout/ok "no node has any taints") true)))

      (nil? node)
      (do (stdout/error "no node selected") false)

      (nil? taint)
      (do (stdout/error "no taint selected") false)

      :else
      (flow/change!
       {:confirmation {:action "remove a taint - pods may start scheduling onto the node"
                       :target (format "%s (%s)" node cluster)
                       :items [taint]}
        :announce! #(announce/announce! cluster announcement-data
                                                     (format "Remove taint %s from node %s" taint node))
        :effect (remove-taint-effect context node taint)
        :post-checks [(gone-check context node taint)]}))))

(runbook/execute!
 {:description "Removes a single taint from a single node"
  :options options
  :prerequisites prerequisites
  :action remove-taint})
