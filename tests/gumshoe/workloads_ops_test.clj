;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns gumshoe.workloads-ops-test
  (:require [briko.json :as json]
            [clojure.test :refer [deftest is testing]]
            [gumshoe.kubectl :as kubectl]
            [gumshoe.shell :as shell]
            [gumshoe.testing.commands :as commands]
            [gumshoe.workloads :as workloads]))

(defn- deployment
  [& {:keys [replicas paused generation observed updated available current]
      :or {replicas 3 generation 2 observed 2}}]
  {:metadata {:namespace "shop" :name "web" :generation generation}
   :spec (cond-> {:replicas replicas} paused (assoc :paused true))
   :status {:observedGeneration observed :replicas (or current replicas)
            :updatedReplicas (or updated replicas) :availableReplicas (or available replicas)}})

(deftest picks-name-kind-and-object
  (is (= {:kind "Deployment" :type "deployments" :namespace "shop" :name "web"}
         (workloads/parse-pick "Deployment shop/web")))
  (is (= {:kind "DaemonSet" :type "daemonsets" :namespace "kube-system" :name "agent"}
         (workloads/parse-pick "  DaemonSet kube-system/agent ")))
  (doseq [bad [nil "" "Deployment web" "Pod shop/web" "Deployment shop/web extra" "shop/web"]]
    (is (nil? (workloads/parse-pick bad)) (pr-str bad))))

(deftest picks-list-every-accepted-workload-sorted
  (is (= ["Deployment a/x" "Deployment b/x" "StatefulSet a/db"]
         (workloads/picks [["Deployment" {:items [{:metadata {:namespace "b" :name "x"}}
                                                  {:metadata {:namespace "a" :name "x"}}
                                                  {:metadata {:namespace "a" :name "skip"}}]}]
                           ["StatefulSet" {:items [{:metadata {:namespace "a" :name "db"}}]}]
                           ["DaemonSet" nil]]
                          (fn [_ workload] (not= "skip" (get-in workload [:metadata :name])))))))

(deftest desired-replicas-per-kind
  (is (= 3 (workloads/desired-replicas "Deployment" (deployment))))
  (is (= 1 (workloads/desired-replicas "StatefulSet" {:spec {}})) "unset means one")
  (is (= 0 (workloads/desired-replicas "Deployment" (deployment :replicas 0))))
  (is (= 4 (workloads/desired-replicas "DaemonSet" {:status {:desiredNumberScheduled 4}})))
  (is (= 0 (workloads/desired-replicas "DaemonSet" {}))))

(deftest a-deployment-is-rolled-out-once-every-pod-is-new-and-available
  (is (workloads/rolled-out? "Deployment" (deployment)))
  (is (not (workloads/rolled-out? "Deployment" (deployment :observed 1))) "the new spec is not observed yet")
  (is (not (workloads/rolled-out? "Deployment" (deployment :updated 2))))
  (is (not (workloads/rolled-out? "Deployment" (deployment :available 2))))
  (is (not (workloads/rolled-out? "Deployment" (deployment :current 4))) "an old pod still terminates")
  (is (not (workloads/rolled-out? "Deployment" nil))))

(deftest a-statefulset-is-rolled-out-on-its-update-revision
  (let [sts (fn [& {:keys [current update ready strategy]}]
              {:metadata {:generation 1}
               :spec (cond-> {:replicas 2} strategy (assoc :updateStrategy {:type strategy}))
               :status {:observedGeneration 1 :updatedReplicas 2 :readyReplicas (or ready 2)
                        :currentRevision current :updateRevision update}})]
    (is (workloads/rolled-out? "StatefulSet" (sts :current "r2" :update "r2")))
    (is (not (workloads/rolled-out? "StatefulSet" (sts :current "r1" :update "r2"))))
    (is (not (workloads/rolled-out? "StatefulSet" (sts :current "r2" :update "r2" :ready 1))))
    (is (workloads/rolled-out? "StatefulSet" (sts)) "no revisions reported")))

(deftest a-daemonset-is-rolled-out-on-every-scheduled-node
  (let [ds (fn [updated available] {:metadata {:generation 3}
                                    :status {:observedGeneration 3 :desiredNumberScheduled 3
                                             :updatedNumberScheduled updated :numberAvailable available}})]
    (is (workloads/rolled-out? "DaemonSet" (ds 3 3)))
    (is (not (workloads/rolled-out? "DaemonSet" (ds 2 3))))
    (is (not (workloads/rolled-out? "DaemonSet" (ds 3 2))))))

(deftest restart-refusals
  (is (nil? (workloads/restart-refusal "Deployment" (deployment))))
  (is (= "the workload no longer exists" (workloads/restart-refusal "Deployment" nil)))
  (is (re-find #"paused" (workloads/restart-refusal "Deployment" (deployment :paused true))))
  (is (re-find #"no pods" (workloads/restart-refusal "Deployment" (deployment :replicas 0))))
  (is (re-find #"OnDelete" (workloads/restart-refusal "StatefulSet" {:spec {:replicas 2 :updateStrategy {:type "OnDelete"}}})))
  (is (nil? (workloads/restart-refusal "StatefulSet" {:spec {:replicas 2 :updateStrategy {:type "RollingUpdate"}}})))
  (is (re-find #"no pods" (workloads/restart-refusal "DaemonSet" {:status {:desiredNumberScheduled 0}}))))

(deftest the-restart-command
  (is (= ["--namespace=shop" "rollout" "restart" "deployment/web"]
         (workloads/restart-args {:type "deployments" :namespace "shop" :name "web"})))
  (is (= ["--namespace=db" "rollout" "restart" "statefulset/pg"]
         (workloads/restart-args {:type "statefulsets" :namespace "db" :name "pg"}))))

;; --- scale ---------------------------------------------------------------------

(defn- hpa [kind name & {:keys [min max namespace] :or {min 2 max 6 namespace "shop"}}]
  {:metadata {:namespace namespace :name (str name "-hpa")}
   :spec {:scaleTargetRef {:kind kind :name name} :minReplicas min :maxReplicas max}})

(deftest the-managing-hpa
  (is (= "web-hpa" (get-in (workloads/managing-hpa {:items [(hpa "Deployment" "web")]} "Deployment" (deployment)) [:metadata :name])))
  (is (nil? (workloads/managing-hpa {:items [(hpa "StatefulSet" "web")]} "Deployment" (deployment))) "another kind")
  (is (nil? (workloads/managing-hpa {:items [(hpa "Deployment" "web" :namespace "other")]} "Deployment" (deployment))) "another namespace")
  (is (nil? (workloads/managing-hpa nil "Deployment" (deployment)))))

(deftest scale-refusals
  (is (nil? (workloads/scale-refusal "Deployment" (deployment) nil 5)))
  (is (nil? (workloads/scale-refusal "Deployment" (deployment) nil 0)) "zero is a count")
  (doseq [bad [nil -1 2.5 "3"]]
    (is (re-find #"--replicas must be" (workloads/scale-refusal "Deployment" (deployment) nil bad)) (pr-str bad)))
  (is (re-find #"not scaled by a replica count" (workloads/scale-refusal "DaemonSet" {:spec {}} nil 2)))
  (is (= "the workload no longer exists" (workloads/scale-refusal "Deployment" nil nil 2)))
  (is (= "HorizontalPodAutoscaler web-hpa manages its replicas (2 to 6) and would undo this - change the HPA instead"
         (workloads/scale-refusal "Deployment" (deployment) {:items [(hpa "Deployment" "web")]} 5)))
  (is (= "it runs 3 replica(s) already" (workloads/scale-refusal "Deployment" (deployment) nil 3))))

(deftest the-confirmation-names-the-change
  (is (= ["scale Deployment shop/web from 3 to 5 replica(s)"] (workloads/scale-items "Deployment" (deployment) 5)))
  (is (= ["scale Deployment shop/web from 3 to 0 replica(s)" "no pod serves it afterwards"]
         (workloads/scale-items "Deployment" (deployment) 0)))
  (is (= ["scale StatefulSet shop/web from 3 to 1 replica(s)"
          "the pods with the highest ordinals go first; their PersistentVolumeClaims stay"]
         (workloads/scale-items "StatefulSet" (deployment) 1))))

(defn- statefulset
  [& {:keys [replicas when-scaled templates start] :or {replicas 3 templates ["data"]}}]
  {:metadata {:namespace "shop" :name "pg" :generation 2}
   :spec (cond-> {:replicas replicas
                  :volumeClaimTemplates (mapv (fn [t] {:metadata {:name t}}) templates)}
           when-scaled (assoc :persistentVolumeClaimRetentionPolicy {:whenScaled when-scaled :whenDeleted "Retain"})
           start (assoc :ordinals {:start start}))})

(deftest claims-deleted-on-scale-down
  (is (= [] (workloads/claims-deleted-on-scale-down (statefulset) 1)) "no policy retains them")
  (is (= [] (workloads/claims-deleted-on-scale-down (statefulset :when-scaled "Retain") 1)))
  (is (= ["data-pg-1" "data-pg-2"] (workloads/claims-deleted-on-scale-down (statefulset :when-scaled "Delete") 1)))
  (is (= ["data-pg-0" "data-pg-1" "data-pg-2" "wal-pg-0" "wal-pg-1" "wal-pg-2"]
         (workloads/claims-deleted-on-scale-down (statefulset :when-scaled "Delete" :templates ["data" "wal"]) 0)))
  (is (= ["data-pg-6"] (workloads/claims-deleted-on-scale-down (statefulset :when-scaled "Delete" :start 4) 2))
      "the ordinals start at spec.ordinals.start")
  (is (= [] (workloads/claims-deleted-on-scale-down (statefulset :when-scaled "Delete") 5)) "a scale-up deletes nothing")
  (is (= [] (workloads/claims-deleted-on-scale-down (statefulset :when-scaled "Delete" :templates []) 1)) "no claim templates"))

(deftest scaling-down-a-statefulset-that-deletes-its-claims
  (let [sts (statefulset :when-scaled "Delete")]
    (testing "the confirmation names the claims the controller deletes"
      (let [items (workloads/scale-items "StatefulSet" sts 1)]
        (is (= ["scale StatefulSet shop/pg from 3 to 1 replica(s)"
                "the pods with the highest ordinals go first; its persistentVolumeClaimRetentionPolicy.whenScaled is Delete, so the controller deletes their PersistentVolumeClaims data-pg-1, data-pg-2"]
               items))
        (is (not-any? #(re-find #"PersistentVolumeClaims stay" %) items))))
    (testing "the scale is refused, since its confirmation is not destructive"
      (is (= "its persistentVolumeClaimRetentionPolicy.whenScaled is Delete, so scaling it to 1 deletes the PersistentVolumeClaims data-pg-1, data-pg-2 and, under a Delete reclaim policy, their volumes - set whenScaled to Retain first to keep them"
             (workloads/scale-refusal "StatefulSet" sts nil 1)))
      (is (re-find #"data-pg-0, data-pg-1, data-pg-2" (workloads/scale-refusal "StatefulSet" sts nil 0)) "to zero, every claim"))
    (testing "a scale-up and a retained claim are not refused"
      (is (nil? (workloads/scale-refusal "StatefulSet" sts nil 5)))
      (is (nil? (workloads/scale-refusal "StatefulSet" (statefulset :when-scaled "Retain") nil 1)))
      (is (= ["scale StatefulSet shop/pg from 3 to 1 replica(s)"
              "the pods with the highest ordinals go first; their PersistentVolumeClaims stay"]
             (workloads/scale-items "StatefulSet" (statefulset :when-scaled "Retain") 1))))))

(deftest scaled-compares-the-wanted-count
  (let [at (fn [replicas ready & {:keys [observed spec] :or {observed 2}}]
             {:metadata {:generation 2} :spec {:replicas (or spec replicas)}
              :status {:observedGeneration observed :replicas replicas :readyReplicas ready}})]
    (is (workloads/scaled? (at 5 5) 5))
    (is (not (workloads/scaled? (at 3 3) 5)) "the old count is not the wanted one")
    (is (not (workloads/scaled? (at 5 4) 5)))
    (is (not (workloads/scaled? (at 5 5 :observed 1) 5)) "the new spec is not observed yet")
    (is (workloads/scaled? {:metadata {:generation 2} :spec {:replicas 0} :status {:observedGeneration 2}} 0) "zero reports no counts")
    (is (not (workloads/scaled? nil 0)))))

(deftest scaled-needs-the-spec-to-want-the-count
  ;; a quota refusing the third pod keeps spec 3 at status 2/2 with the
  ;; generation observed: scaling to 2 still has to write spec.replicas
  (let [stuck {:metadata {:generation 1} :spec {:replicas 3}
               :status {:observedGeneration 1 :replicas 2 :readyReplicas 2}}]
    (is (not (workloads/scaled? stuck 2)))
    (is (workloads/scaled? (assoc-in stuck [:spec :replicas] 2) 2)))
  (is (not (workloads/scaled? {:metadata {:generation 1} :spec {:replicas 2}
                               :status {:observedGeneration 1 :replicas 3 :readyReplicas 3}} 3))
      "a surge above spec 2 is no scale to 3")
  (is (workloads/scaled? {:metadata {:generation 1} :spec {}
                          :status {:observedGeneration 1 :replicas 1 :readyReplicas 1}} 1)
      "an unset spec.replicas wants one"))

(deftest scaled-to-zero-waits-for-terminating-pods
  (let [workload {:metadata {:namespace "shop" :name "web" :generation 2}
                  :spec {:replicas 0 :selector {:matchLabels {:app "web"}}}
                  :status {:observedGeneration 2 :replicas 0}}
        pod (fn [& {:keys [labels namespace] :or {labels {:app "web"} namespace "shop"}}]
              {:metadata {:namespace namespace :name "web-1" :labels labels
                          :deletionTimestamp "2026-12-18T10:00:00Z"}})]
    (is (not (workloads/scaled? workload 0 {:ok? true :items [(pod)]}))
        "a terminating pod still runs through its grace period")
    (is (workloads/scaled? workload 0 {:ok? true :items []}))
    (is (workloads/scaled? workload 0 {:ok? true :items [(pod :labels {:app "other"})]}) "a pod the selector leaves out")
    (is (workloads/scaled? workload 0 {:ok? true :items [(pod :namespace "other")]}) "a pod of another namespace")
    (is (not (workloads/scaled? workload 0 {:ok? false :items []})) "an unanswered read proves no pod gone")
    (is (not (workloads/scaled? workload 0 nil)))
    (is (not (workloads/scaled? (assoc-in workload [:status :terminatingReplicas] 1) 0))
        "the status counts the terminating pods where the API serves it")
    (is (workloads/scaled? (assoc-in workload [:status :terminatingReplicas] 0) 0 {:ok? true :items []}))
    (is (workloads/scaled? (assoc workload :spec {:replicas 3 :selector {:matchLabels {:app "web"}}}
                                  :status {:observedGeneration 2 :replicas 3 :readyReplicas 3})
                           3 nil)
        "above zero the ready count says the pods serve, so no pod read is needed")))

(deftest the-scale-command
  (is (= ["--namespace=shop" "scale" "deployments/web" "--replicas=0"]
         (workloads/scale-args {:type "deployments" :namespace "shop" :name "web"} 0))))

;; --- rollback ------------------------------------------------------------------

(defn- rs [name revision image & {:keys [owner uid] :or {owner "web" uid "uid-web"}}]
  {:metadata {:namespace "shop" :name name :annotations {:deployment.kubernetes.io/revision (str revision)}
              :ownerReferences [{:kind "Deployment" :name owner :uid uid}]}
   :spec {:template {:spec {:containers [{:name "app" :image image}]}}}})

(defn- web [revision image & {:keys [paused]}]
  (-> (deployment)
      (assoc-in [:metadata :uid] "uid-web")
      (assoc-in [:metadata :annotations] {:deployment.kubernetes.io/revision (str revision)})
      (assoc-in [:spec :template :spec :containers] [{:name "app" :image image}])
      (cond-> paused (assoc-in [:spec :paused] true))))

(def ^:private history
  {:items [(rs "web-a" 5 "web:1.0") (rs "web-c" 7 "web:1.2") (rs "web-b" 6 "web:1.1")
           (rs "other-x" 9 "other:1" :owner "other" :uid "uid-other")
           (rs "web-old" 4 "web:0.9" :uid "uid-of-a-deleted-web")]})

(deftest revisions-come-from-owned-replicasets-newest-first
  (is (= [{:revision 7 :source "web-c" :images ["web:1.2"]}
          {:revision 6 :source "web-b" :images ["web:1.1"]}
          {:revision 5 :source "web-a" :images ["web:1.0"]}]
         (workloads/revisions "Deployment" (web 7 "web:1.2") history)))
  (testing "without a uid the owner name decides"
    (is (= 4 (count (workloads/revisions "Deployment" (update (web 7 "web:1.2") :metadata dissoc :uid) history))))))

(deftest the-rollback-target
  (is (= 6 (:revision (workloads/rollback-target "Deployment" (web 7 "web:1.2") history nil))) "the previous revision")
  (is (= 5 (:revision (workloads/rollback-target "Deployment" (web 7 "web:1.2") history 5))))
  (is (nil? (workloads/rollback-target "Deployment" (web 7 "web:1.2") history 3)))
  (is (nil? (workloads/rollback-target "Deployment" (web 5 "web:1.0") history nil)) "the oldest has nothing before it"))

(deftest rollback-refusals
  (is (nil? (workloads/rollback-refusal "Deployment" (web 7 "web:1.2") history nil)))
  (is (= "the Deployment no longer exists" (workloads/rollback-refusal "Deployment" nil history nil)))
  (is (re-find #"paused" (workloads/rollback-refusal "Deployment" (web 7 "web:1.2" :paused true) history nil)))
  (is (= "revision 7 is the current one" (workloads/rollback-refusal "Deployment" (web 7 "web:1.2") history 7)))
  (is (= "revision 3 is not among the Deployment's ReplicaSets" (workloads/rollback-refusal "Deployment" (web 7 "web:1.2") history 3)))
  (is (= "the Deployment has no earlier revision to go back to" (workloads/rollback-refusal "Deployment" (web 5 "web:1.0") history nil))))

(deftest the-rollback-confirmation-names-both-revisions
  (is (= ["roll Deployment shop/web back from revision 7 (web:1.2) to revision 6 (web:1.1)"
          "the rollback becomes a new revision; the Deployment's source (Git, a chart) still holds the newer one and will reapply it"]
         (workloads/rollback-items "Deployment" (web 7 "web:1.2") history nil))))

(deftest rolled-back-reads-images-and-rollout
  (let [target {:revision 6 :images ["web:1.1"]}]
    (is (workloads/rolled-back? "Deployment" (web 8 "web:1.1") target))
    (is (not (workloads/rolled-back? "Deployment" (web 7 "web:1.2") target)))
    (is (not (workloads/rolled-back? "Deployment" (assoc-in (web 8 "web:1.1") [:status :updatedReplicas] 1) target)))
    (is (not (workloads/rolled-back? "Deployment" nil target)))))

(deftest the-rollback-command
  (is (= ["--namespace=shop" "rollout" "undo" "deployment/web" "--to-revision=6"]
         (workloads/rollback-args {:type "deployments" :namespace "shop" :name "web"} 6)))
  (is (= ["--namespace=db" "rollout" "undo" "statefulset/pg" "--to-revision=2"]
         (workloads/rollback-args {:type "statefulsets" :namespace "db" :name "pg"} 2)))
  (is (= ["--namespace=kube-system" "rollout" "undo" "daemonset/agent" "--to-revision=1"]
         (workloads/rollback-args {:type "daemonsets" :namespace "kube-system" :name "agent"} 1))))

;; ControllerRevisions as the API server returns them: the revision is a field,
;; the template sits under data.spec, and the restored one is renumbered highest.
(defn- revision [owner-kind owner name number image & {:keys [uid] :or {uid "uid-pg"}}]
  {:metadata {:namespace "db" :name name :ownerReferences [{:kind owner-kind :name owner :uid uid :controller true}]}
   :revision number
   :data {:spec {:template {:spec {:containers [{:name "c" :image image}]}}}}})

(defn- pg [image & {:keys [strategy partition updated] :or {updated 3}}]
  {:metadata {:namespace "db" :name "pg" :uid "uid-pg" :generation 4}
   :spec (cond-> {:replicas 3 :template {:spec {:containers [{:name "c" :image image}]}}}
           strategy (assoc-in [:updateStrategy :type] strategy)
           partition (assoc :updateStrategy {:type "RollingUpdate" :rollingUpdate {:partition partition}}))
   :status {:observedGeneration 4 :updatedReplicas updated :readyReplicas 3
            :currentRevision "pg-c" :updateRevision "pg-c"}})

(def ^:private pg-history
  {:items [(revision "StatefulSet" "pg" "pg-a" 1 "pg:16.1") (revision "StatefulSet" "pg" "pg-c" 3 "pg:16.3")
           (revision "StatefulSet" "pg" "pg-b" 2 "pg:16.2")
           (revision "DaemonSet" "pg" "pg-ds" 9 "agent:1" :uid "uid-other")
           (revision "StatefulSet" "pg" "pg-gone" 8 "pg:15" :uid "uid-of-a-deleted-pg")]})

(deftest statefulset-revisions-come-from-controllerrevisions
  (is (= [{:revision 3 :source "pg-c" :images ["pg:16.3"]}
          {:revision 2 :source "pg-b" :images ["pg:16.2"]}
          {:revision 1 :source "pg-a" :images ["pg:16.1"]}]
         (workloads/revisions "StatefulSet" (pg "pg:16.3") pg-history))
      "only its own kind and uid")
  (is (= 3 (workloads/current-revision "StatefulSet" (pg "pg:16.3") pg-history)) "the highest is the current one")
  (is (nil? (workloads/current-revision "StatefulSet" (pg "pg:16.3") {:items []}))))

(deftest statefulset-rollback-targets-and-refusals
  (is (= {:revision 2 :source "pg-b" :images ["pg:16.2"]} (workloads/rollback-target "StatefulSet" (pg "pg:16.3") pg-history nil)))
  (is (= 1 (:revision (workloads/rollback-target "StatefulSet" (pg "pg:16.3") pg-history 1))))
  (is (nil? (workloads/rollback-refusal "StatefulSet" (pg "pg:16.3") pg-history nil)))
  (is (= "the StatefulSet no longer exists" (workloads/rollback-refusal "StatefulSet" nil pg-history nil)))
  (is (= "revision 3 is the current one" (workloads/rollback-refusal "StatefulSet" (pg "pg:16.3") pg-history 3)))
  (is (= "revision 5 is not among the StatefulSet's ControllerRevisions" (workloads/rollback-refusal "StatefulSet" (pg "pg:16.3") pg-history 5)))
  (is (= "the StatefulSet has no earlier revision to go back to"
         (workloads/rollback-refusal "StatefulSet" (pg "pg:16.1") {:items [(revision "StatefulSet" "pg" "pg-a" 1 "pg:16.1")]} nil)))
  (is (= "the StatefulSet updates OnDelete, so a rollback replaces no pod until each is deleted by hand"
         (workloads/rollback-refusal "StatefulSet" (pg "pg:16.3" :strategy "OnDelete") pg-history nil)))
  (is (= "the StatefulSet's rollingUpdate.partition is 2, so pods below it stay on their revision and the rollback never completes"
         (workloads/rollback-refusal "StatefulSet" (pg "pg:16.3" :partition 2) pg-history nil)))
  (is (nil? (workloads/rollback-refusal "StatefulSet" (pg "pg:16.3" :partition 0) pg-history nil)) "partition 0 updates every pod"))

(deftest statefulset-rollback-confirmation
  (is (= ["roll StatefulSet db/pg back from revision 3 (pg:16.3) to revision 2 (pg:16.2)"
          "a StatefulSet replaces its pods one at a time from the highest ordinal, and restores only the pod template - volumes keep what the newer revision wrote"
          "the rollback becomes a new revision; the StatefulSet's source (Git, a chart) still holds the newer one and will reapply it"]
         (workloads/rollback-items "StatefulSet" (pg "pg:16.3") pg-history nil))))

(deftest statefulset-rolled-back
  (let [target {:revision 2 :images ["pg:16.2"]}]
    (is (workloads/rolled-back? "StatefulSet" (pg "pg:16.2") target))
    (is (not (workloads/rolled-back? "StatefulSet" (pg "pg:16.2" :updated 1) target)) "still replacing pods")
    (is (not (workloads/rolled-back? "StatefulSet" (pg "pg:16.3") target)))))

(def ^:private agent-history
  {:items [(revision "DaemonSet" "agent" "agent-a" 1 "agent:1" :uid "uid-agent")
           (revision "DaemonSet" "agent" "agent-b" 2 "agent:2" :uid "uid-agent")]})

(defn- agent-ds [image & {:keys [updated strategy] :or {updated 2}}]
  {:metadata {:namespace "db" :name "agent" :uid "uid-agent" :generation 2}
   :spec (cond-> {:template {:spec {:containers [{:name "c" :image image}]}}}
           strategy (assoc-in [:updateStrategy :type] strategy))
   :status {:observedGeneration 2 :desiredNumberScheduled 2 :updatedNumberScheduled updated :numberAvailable 2}})

(deftest daemonset-rollback
  (is (= 1 (:revision (workloads/rollback-target "DaemonSet" (agent-ds "agent:2") agent-history nil))))
  (is (nil? (workloads/rollback-refusal "DaemonSet" (agent-ds "agent:2") agent-history nil)))
  (is (= "the DaemonSet updates OnDelete, so a rollback replaces no pod until each is deleted by hand"
         (workloads/rollback-refusal "DaemonSet" (agent-ds "agent:2" :strategy "OnDelete") agent-history nil)))
  (is (= ["roll DaemonSet db/agent back from revision 2 (agent:2) to revision 1 (agent:1)"
          "the rollback becomes a new revision; the DaemonSet's source (Git, a chart) still holds the newer one and will reapply it"]
         (workloads/rollback-items "DaemonSet" (agent-ds "agent:2") agent-history nil)))
  (is (workloads/rolled-back? "DaemonSet" (agent-ds "agent:1") {:revision 1 :images ["agent:1"]}))
  (is (not (workloads/rolled-back? "DaemonSet" (agent-ds "agent:1" :updated 1) {:revision 1 :images ["agent:1"]}))))

(deftest every-kind-has-a-history
  (is (= (set (map second workloads/types)) (set (keys workloads/history-types)))))

;; --- deployment pause / resume ---------------------------------------------------

(deftest paused-reads-only-true
  (is (workloads/paused? (deployment :paused true)))
  (is (not (workloads/paused? (deployment))))
  (is (not (workloads/paused? (assoc-in (deployment) [:spec :paused] false)))))

(deftest pause-refusals
  (is (nil? (workloads/pause-refusal (deployment) true)))
  (is (nil? (workloads/pause-refusal (deployment :paused true) false)))
  (is (= "it is paused already" (workloads/pause-refusal (deployment :paused true) true)))
  (is (= "it is not paused" (workloads/pause-refusal (deployment) false)))
  (is (= "the Deployment no longer exists" (workloads/pause-refusal nil true)))
  (is (= "the Deployment no longer exists" (workloads/pause-refusal nil false))))

(deftest pausing-says-what-follows
  (is (= ["pause Deployment shop/web - changes to its pod template are kept but not rolled out until it is resumed"
          "rollout restart and rollback refuse a paused Deployment"]
         (workloads/pause-items (deployment) nil true)))
  (testing "a rollout in progress stops where it is"
    (is (= "its rollout in progress stops where it is (1 of 3 pods updated), old and new pods side by side"
           (second (workloads/pause-items (deployment :updated 1) nil true)))))
  (testing "an autoscaler keeps scaling"
    (is (some #{"HorizontalPodAutoscaler web keeps scaling it - pausing stops rollouts, not scaling"}
              (workloads/pause-items (deployment) "web" true))))
  (testing "resuming"
    (is (= ["resume Deployment shop/web - every pod template change made while it was paused rolls out now"]
           (workloads/pause-items (deployment :paused true) "web" false)))))

(deftest the-pause-commands
  (is (= ["--namespace=shop" "rollout" "pause" "deployment/web"] (workloads/pause-args {:namespace "shop" :name "web"} true)))
  (is (= ["--namespace=shop" "rollout" "resume" "deployment/web"] (workloads/pause-args {:namespace "shop" :name "web"} false))))

(deftest pause-applied-checks-the-controller
  (testing "paused, once observed"
    (is (workloads/pause-applied? (deployment :paused true) true))
    (is (not (workloads/pause-applied? (deployment :paused true :generation 3 :observed 2) true)) "not yet observed")
    (is (not (workloads/pause-applied? (deployment) true))))
  (testing "resumed, once rolled out"
    (is (workloads/pause-applied? (deployment) false))
    (is (not (workloads/pause-applied? (deployment :updated 1) false)) "still rolling out")
    (is (not (workloads/pause-applied? (deployment :paused true) false))))
  (is (not (workloads/pause-applied? nil true))))

;; --- cronjob suspend / resume ----------------------------------------------------

(defn- cronjob [& {:keys [suspend active deadline]}]
  {:metadata {:namespace "batch" :name "backup"}
   :spec (cond-> {:schedule "0 3 * * *"} (some? suspend) (assoc :suspend suspend) deadline (assoc :startingDeadlineSeconds deadline))
   :status (cond-> {} active (assoc :active (vec (repeat active {:kind "Job"}))))})

(deftest suspended-reads-only-true
  (is (workloads/suspended? (cronjob :suspend true)))
  (is (not (workloads/suspended? (cronjob :suspend false))))
  (is (not (workloads/suspended? (cronjob))) "unset is running"))

(deftest suspend-refusals
  (is (nil? (workloads/suspend-refusal (cronjob) true)))
  (is (nil? (workloads/suspend-refusal (cronjob :suspend true) false)))
  (is (= "it is suspended already" (workloads/suspend-refusal (cronjob :suspend true) true)))
  (is (= "it is not suspended" (workloads/suspend-refusal (cronjob) false)))
  (is (= "the CronJob no longer exists" (workloads/suspend-refusal nil true))))

(deftest suspend-and-resume-say-what-follows
  (is (= ["suspend CronJob batch/backup - no new Job starts until it is resumed"] (workloads/suspend-items (cronjob) true)))
  (is (= ["suspend CronJob batch/backup - no new Job starts until it is resumed" "2 Job(s) it started keep running"]
         (workloads/suspend-items (cronjob :active 2) true)))
  (is (= ["resume CronJob batch/backup on its schedule 0 3 * * *"
          "without startingDeadlineSeconds, a run missed while it was suspended starts at once"]
         (workloads/suspend-items (cronjob :suspend true) false)))
  (is (= ["resume CronJob batch/backup on its schedule 0 3 * * *"]
         (workloads/suspend-items (cronjob :suspend true :deadline 300) false))))

(deftest the-suspend-patch
  (is (= ["--namespace=batch" "patch" "cronjob" "backup" "--type=merge" "--patch={\"spec\":{\"suspend\":true}}"]
         (workloads/suspend-args "batch" "backup" true)))
  (is (= "--patch={\"spec\":{\"suspend\":false}}" (last (workloads/suspend-args "batch" "backup" false)))))

(deftest a-scale-is-refused-when-the-autoscalers-could-not-be-read
  (is (re-find #"could not read the HorizontalPodAutoscalers"
               (str (workloads/scale-refusal-given "Deployment" (deployment) {:ok? false :items []} 5))))
  (is (nil? (workloads/scale-refusal-given "Deployment" (deployment) {:ok? true :items []} 5))
      "an answered read without autoscalers lets the scale through"))

(def ^:private prefixed-workload
  (kubectl/parse-json
   (json/write-string
    {"kind" "Deployment"
     "metadata" {"namespace" "shop" "name" "web" "generation" 2}
     "spec" {"replicas" 0 "selector" {"matchLabels" {"app.kubernetes.io/name" "web"}}}
     "status" {"observedGeneration" 2}})))

(defn- label-selecting-cluster
  "kubectl holding one terminating pod labelled app.kubernetes.io/name=web: a
   read answers with it only under that selector. Records every argv."
  [commands]
  (fn [& argv]
    (swap! commands conj (vec argv))
    {:exit 0 :err ""
     :out (json/write-string
           {"items" (if (some #{"--selector=app.kubernetes.io/name=web"} argv)
                      [{"metadata" {"namespace" "shop" "name" "web-1"
                                    "deletionTimestamp" "2026-01-01T00:00:00Z"
                                    "labels" {"app.kubernetes.io/name" "web"}}}]
                      [])})}))

(deftest a-workloads-pods-are-read-by-its-whole-label-keys
  (let [commands (atom [])]
    (shell/with-runner (commands/answering (label-selecting-cluster commands))
      (workloads/workload-pods "ctx" prefixed-workload))
    (is (= 1 (count @commands)))
    (is (some #{"--namespace=shop"} (first @commands)))
    (is (some #{"--selector=app.kubernetes.io/name=web"} (first @commands)))))

(deftest scaled-to-zero-waits-for-terminating-pods-under-a-prefixed-selector
  (shell/with-runner (commands/answering (label-selecting-cluster (atom [])))
    (is (workloads/scaled? prefixed-workload 0) "the status alone already reads as scaled")
    (is (not (workloads/scaled? prefixed-workload 0 (workloads/workload-pods "ctx" prefixed-workload))))))
