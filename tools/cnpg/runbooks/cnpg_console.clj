;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns runbooks.cnpg.cnpg-console
  "Reads every instance of a CloudNativePG cluster - WAL positions, recovery
   state, replication slots - and proposes which instance a promotion would
   discard least from. Read-only unless --promote names an instance, and that
   path asks for approval before it writes anything."
  (:require [clojure.string :as str]
            [gumshoe.cnpg-console :as console]
            [gumshoe.cnpg.instances :as inst]
            [gumshoe.cnpg.operations :as operations]
            [gumshoe.command :as command]
            [gumshoe.detectives.cnpg :as cnpg]
            [gumshoe.effect :as effect]
            [gumshoe.flow :as flow]
            [gumshoe.kube-context :as kube-context]
            [gumshoe.kubectl :as kubectl]
            [gumshoe.runbook :as runbook]
            [gumshoe.select :as select]
            [gumshoe.stdout :as stdout]))

(def cluster-select
  "The cluster to read. Its candidates come from the run's one read of the
   clusters, so the action adds them."
  {:mode :namespaced :label "Cluster" :namespace-flag :namespace :name-flag :cluster
   :empty-message "no CloudNativePG Cluster exists"
   :on-empty :fail})

(def options
  (select/options cluster-select
                  {:namespace {:desc "Namespace of the cluster - interactive selection when omitted"}
                   :cluster {:desc "Name of the cluster - interactive selection when omitted"}
                   :promote {:desc "Promote this instance to primary - asks for approval first"
                             :coerce :string}}))

(def prerequisites
  {:installed-tools ["kubectl" "fzf"]
   :cluster-capabilities []
   :kubectl-can-get [cnpg/cluster-type "pods"]})

(def ^:private instance-sql
  ;; a primary is not in recovery and so has no receive LSN; its position is
  ;; pg_current_wal_lsn, without which it ranks below every standby
  (str "select pg_is_in_recovery(), "
       "coalesce((case when pg_is_in_recovery() "
       "then pg_last_wal_receive_lsn() else pg_current_wal_lsn() end)::text, ''), "
       "coalesce(pg_last_wal_replay_lsn()::text, ''), "
       "coalesce((now() - pg_last_xact_replay_timestamp())::text, '')"))

(def ^:private slot-sql
  (str "select slot_name, active, wal_status, "
       "coalesce(pg_size_pretty(safe_wal_size), '') from pg_replication_slots"))

(defn- psql
  "The answer of a query on one instance, nil unless the exec exited 0."
  [context namespace pod sql]
  (kubectl/exec-answer context namespace pod "postgres"
                       ["psql" "-U" "postgres" "-tAF|" "-c" sql]))

(defn- read-instance
  [context namespace pod]
  (console/instance-reading pod (psql context namespace pod instance-sql)))

(defn- read-slots
  [context namespace pod]
  (console/slot-reading pod (psql context namespace pod slot-sql)))

(defn- print-readings!
  [readings]
  (stdout/print-section "Instances")
  (doseq [{:keys [instance readable? in-recovery? receive-lsn replay-lsn replay-lag]} readings]
    (if readable?
      (stdout/print-data-table {:instance instance
                                :in-recovery (str in-recovery?)
                                :received receive-lsn
                                :replayed replay-lsn
                                :last-replay-age (if (str/blank? replay-lag) "never" replay-lag)})
      (stdout/print-data-table {:instance instance
                                :in-recovery "unreadable"
                                :received "unreadable"
                                :replayed "unreadable"
                                :last-replay-age "unreadable"}))))

(defn- promote-effect
  [context namespace cluster instance]
  (effect/plan
   (effect/note (format "promoting %s discards any WAL the other instances received beyond it"
                        instance))
   (effect/kubectl-plugin context "cnpg" "promote" (str "--namespace=" namespace) cluster instance)))

(defn promote-refusal
  "Why --promote must not run for instance of the cluster object read as
   cluster, among the instance pods instances, or nil. `can-patch-status?`
   (namespace -> boolean) says whether the user may write the Cluster's
   status, which the promotion does; the console's prerequisites cannot ask
   for it, since a read-only run needs no write rights."
  [cluster instances instance can-patch-status?]
  (cond
    (not (some #{instance} instances))
    (format "%s is not an instance of %s" instance (kubectl/namespace-name-of cluster))

    :else
    (or (operations/console-promote-refusal cluster instance)
        (operations/status-rights-refusal can-patch-status? (kubectl/namespace-of cluster)))))

(defn- promote!
  [context namespace cluster instance proposal]
  (if-not (command/installed? "kubectl-cnpg")
    (do (stdout/error "the cnpg kubectl plugin is not installed, so this book will not promote")
        (stdout/warn (format "install it, or promote by hand: kubectl cnpg promote --namespace=%s %s %s"
                             namespace cluster instance))
        false)
    (flow/change!
     {:precondition (fn []
                      ;; read again after the confirmation: a switchover or
                      ;; fence that began meanwhile refuses the promotion
                      (let [live (kubectl/get-namespaced-resource context namespace cnpg/cluster-type cluster)]
                        (if-let [why (operations/console-promote-refusal live instance)]
                          (do (stdout/error (format "refusing to promote %s - %s" instance why)) false)
                          true)))
      :confirmation {:action "promote a Postgres instance to primary"
                     :target (format "%s/%s" namespace cluster)
                     :items (into [(format "promote %s" instance)]
                                  (console/proposal-lines proposal))
                     :destructive? true}
      :effect (promote-effect context namespace cluster instance)
      :post-checks [{:description (format "%s is the cluster's currentPrimary" instance)
                     :timeout 120
                     :check (fn []
                              (= instance
                                 (console/current-primary
                                  (kubectl/items-of (kubectl/get-all context cnpg/cluster-type))
                                  (format "%s/%s" namespace cluster))))}]})))

(defn- console
  [opts _ctx]
  (let [context (kube-context/current-context)
        clusters (delay (kubectl/items-of (kubectl/get-all context cnpg/cluster-type)))
        chosen (select/pick (assoc cluster-select :candidates (fn [_] (mapv kubectl/namespace-name-of @clusters)))
                            opts context)]
    (if (nil? chosen)
      false
      (let [{:keys [namespace name]} (kubectl/namespace-name-map chosen)
            cluster (kubectl/find-item @clusters chosen)
            pods (kubectl/items-of (kubectl/get-all context "pods"))
            instances (mapv kubectl/name-of (inst/instance-pods pods namespace name))]
        (if (empty? instances)
          (do (stdout/error (format "no instance pods found for cluster %s" chosen)) false)
          (let [readings (mapv #(read-instance context namespace %) instances)
                slot-readings (mapv #(read-slots context namespace %)
                                    (map :instance (filter :readable? readings)))
                slots (mapcat :slots slot-readings)
                current (-> cluster :status :currentPrimary)
                proposal (console/proposal
                          readings
                          {:name current
                           :healthy? (boolean (some #{current}
                                                    (-> cluster :status :instancesStatus :healthy)))})]
            (stdout/print-data-table {:cluster chosen
                                      :phase (-> cluster :status :phase)
                                      :current-primary (-> cluster :status :currentPrimary)
                                      :target-primary (-> cluster :status :targetPrimary)
                                      :instances (str/join ", " instances)})
            (print-readings! readings)
            (when (seq slots)
              (stdout/print-section "Replication slots")
              (doseq [{:keys [instance slot-name active wal-status] :as slot} slots]
                (stdout/print-data-table {:on instance :slot slot-name
                                          :active (str active) :wal-status wal-status
                                          :safe-wal-size (console/describe-safe-wal-size slot)}))
              (doseq [line (console/slot-lines slots current)] (stdout/warn line)))
            (doseq [line (console/unread-slot-lines slot-readings)] (stdout/warn line))
            (stdout/print-section "Promotion proposal")
            (doseq [line (console/proposal-lines proposal)] (stdout/warn line))
            (if-let [instance (:promote opts)]
              (if-let [why (promote-refusal cluster instances instance #(operations/can-patch-status? context %))]
                (do (stdout/error (format "refusing to promote %s - %s" instance why)) false)
                (promote! context namespace name instance proposal))
              (do (stdout/ok "read-only run - nothing was changed")
                  true))))))))

(runbook/execute!
 {:description "Reads a CloudNativePG cluster's instances and proposes a promotion target"
  :options options
  :prerequisites prerequisites
  :announce? false
  :change? (fn [opts] (some? (:promote opts)))
  :action console})
