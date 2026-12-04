;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns conformance-fixture.context-key
  "A casebook spec whose :verify destructures :replicas, which neither the
   engine binds nor its :derive declares.")

(def restart
  {:select {:mode :one :label "Pod"}
   :confirm {:action "restart a pod" :destructive? false}
   :derive (fn [{:keys [target]}] {:pods [target]})
   :effect (fn [{:keys [pods]}] [pods])
   :verify (fn [{:keys [pods replicas]}]
             [{:description (str pods " runs " replicas " replicas") :check (constantly true)}])})
