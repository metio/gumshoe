;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns conformance-fixture.kubeconfig
  "A casebook runbook that reads the kubeconfig's current context instead of
   the context its run pinned."
  (:require [gumshoe.kubectl :as kubectl]
            [gumshoe.runbook :as runbook]))

(defn- list-pods
  [_opts _ctx]
  (some? (kubectl/get-all (kubectl/current-context) "pods")))

(runbook/execute!
 {:description "Lists the pods of the current cluster"
  :options {}
  :prerequisites {:installed-tools ["kubectl"]}
  :action list-pods})
