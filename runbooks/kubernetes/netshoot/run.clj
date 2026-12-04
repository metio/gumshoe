;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns runbooks.kubernetes.netshoot.run
  "Starts a standalone interactive netshoot pod in a namespace."
  (:require [gumshoe.effect :as effect]
            [gumshoe.flow :as flow]
            [gumshoe.kube-context :as kube-context]
            [gumshoe.kubectl :as kubectl]
            [gumshoe.runbook :as runbook]
            [gumshoe.select :as select]))

(def namespace-select
  {:mode :one :label "Namespace" :flag :namespace
   :candidates #(kubectl/names-of (kubectl/get-all % "namespaces"))
   :empty-message "the cluster has no namespaces"
   :on-empty :fail})

(def options
  (select/options
   namespace-select
   {:namespace {:desc "The namespace to run netshoot in - interactive selection when omitted"}
    :host-network {:desc "Run netshoot in the node's network namespace"
                   :alias :r
                   :coerce :boolean}}))

(def prerequisites
  {:installed-tools ["kubectl" "kubectl-netshoot" "fzf"]
   :cluster-capabilities []
   :kubectl-can-get ["namespaces"]
   :kubectl-can-create ["pods"]})

(defn- run-netshoot
  [opts _ctx]
  (let [context (kube-context/current-context)
        cluster (kube-context/current-cluster)
        namespace (select/pick namespace-select opts context)
        host-network (boolean (:host-network opts))]
    (if (nil? namespace)
      false
      (flow/change!
       {:confirmation {:action (if host-network
                                 "start a netshoot pod ON THE NODE NETWORK - it sees all node traffic"
                                 "start a netshoot pod")
                       :target cluster
                       :items [(str namespace "/netshoot-shell")]}
        :effect (effect/plan (effect/interactive
                              (effect/kubectl-plugin context "netshoot" "run" "netshoot-shell"
                                                     "--namespace" namespace
                                                     (str "--host-network=" host-network))))}))))

(runbook/execute!
 {:description "Starts a standalone interactive netshoot pod in a namespace"
  :options options
  :prerequisites prerequisites
  :announce? false
  :change? true
  :action run-netshoot})
