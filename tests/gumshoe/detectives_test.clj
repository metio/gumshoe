;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns gumshoe.detectives-test
  (:require [briko.json]
            [clojure.string]
            [clojure.test :refer [deftest is testing]]
            [gumshoe.detective :as detective]
            [gumshoe.subject :as subject]
            [gumshoe.detectives.nodes :as nodes]
            [gumshoe.detectives.pods :as pods]
            [gumshoe.detectives.registry :as registry]
            [gumshoe.detectives.storage :as storage]
            [gumshoe.detectives.namespaces :as namespaces]
            [gumshoe.detectives.workloads :as workloads]))

(defn- summaries
  [findings]
  (set (map :summary findings)))

(deftest pods-detective-test
  (let [evidence {"pods" {:items [{:metadata {:namespace "moodle" :name "web-1"}
                                   :status {:containerStatuses
                                            [{:name "web"
                                              :restartCount 42
                                              :state {:waiting {:reason "CrashLoopBackOff"
                                                                :message "back-off restarting"}}}]}}
                                  {:metadata {:namespace "batch" :name "job-pod"}
                                   :status {:phase "Pending"
                                            :conditions [{:type "PodScheduled"
                                                          :status "False"
                                                          :message "0/3 nodes available"}]}}
                                  {:metadata {:namespace "batch" :name "oneshot"}
                                   :status {:phase "Failed"
                                            :containerStatuses [{:name "worker"
                                                                 :restartCount 0
                                                                 :state {:terminated {:reason "OOMKilled"}}}]}}
                                  {:metadata {:namespace "fine" :name "healthy"}
                                   :status {:phase "Running"
                                            :containerStatuses [{:name "app"
                                                                 :restartCount 0
                                                                 :state {:running {}}}]}}]}}
        findings (pods/detect-unhealthy-pods evidence)]
    (testing "reports crash loops, pending pods, and a one-shot OOM kill but not healthy ones"
      (is (= #{"container web is waiting: CrashLoopBackOff"
               "container worker was OOMKilled"
               "pod is in phase Failed (unknown reason)"
               "pod is stuck in Pending"}
             (summaries findings))))
    (testing "crash loops are critical"
      (is (= :critical
             (:severity (first (filter #(= "container web is waiting: CrashLoopBackOff" (:summary %))
                                       findings))))))))

(deftest nodes-detective-test
  (let [evidence {"nodes" {:items [{:metadata {:name "worker-1"}
                                    :status {:conditions [{:type "Ready" :status "Unknown"}]}}
                                   {:metadata {:name "worker-2"}
                                    :spec {:unschedulable true}
                                    :status {:conditions [{:type "Ready" :status "True"}
                                                          {:type "DiskPressure" :status "True"}
                                                          ;; a node-problem-detector condition - caught generically
                                                          {:type "KernelDeadlock" :status "True"}
                                                          ;; False conditions are healthy and must not fire
                                                          {:type "NetworkUnavailable" :status "False"}]}}]}}
        findings (nodes/detect-node-problems evidence)]
    (is (= #{"node is not Ready (status Unknown)"
             "DiskPressure is active"
             "KernelDeadlock is active"
             "node is cordoned (unschedulable)"}
           (summaries findings))
        "any non-Ready condition with status True is flagged; a False one is not")))

(deftest storage-detective-test
  (let [evidence {"persistentvolumeclaims" {:items [{:metadata {:namespace "moodle" :name "data"}
                                                     :status {:phase "Bound"}}
                                                    {:metadata {:namespace "moodle" :name "stuck"}
                                                     :status {:phase "Pending"}}]}
                  "pods" {:items [{:metadata {:namespace "moodle" :name "web-1"}
                                   :spec {:volumes [{:persistentVolumeClaim {:claimName "data"}}]}}]}
                  "storageclasses" {:items []}}
        findings (storage/detect-storage-problems evidence)]
    (is (= #{"PersistentVolumeClaim is Pending"
             "PersistentVolumeClaim is not used by any pod"}
           (summaries findings)))))

(deftest workloads-detective-test
  (testing "deployments with no ready replicas are critical, partial ones warn"
    (let [evidence {"deployments" {:items [{:metadata {:namespace "moodle" :name "web"}
                                            :spec {:replicas 3}
                                            :status {:readyReplicas 1}}
                                           {:metadata {:namespace "keycloak" :name "kc"}
                                            :spec {:replicas 2}
                                            :status {}}
                                           {:metadata {:namespace "fine" :name "app"}
                                            :spec {:replicas 2}
                                            :status {:readyReplicas 2}}]}}
          findings (workloads/detect-deployment-problems evidence)]
      (is (= #{"Deployment has 1 of 3 replicas ready"
               "Deployment has 0 of 2 replicas ready"}
             (summaries findings)))
      (is (= :critical
             (:severity (first (filter #(= "keycloak/kc" (:component %)) findings)))))))
  (testing "failed jobs are reported"
    (is (= #{"Job failed (BackoffLimitExceeded)"}
           (summaries (workloads/detect-failed-jobs
                       {"jobs" {:items [{:metadata {:namespace "batch" :name "import"}
                                         :status {:conditions [{:type "Failed"
                                                                :status "True"
                                                                :reason "BackoffLimitExceeded"}]}}
                                        {:metadata {:namespace "fine" :name "done"}
                                         :status {:conditions [{:type "Complete"
                                                                :status "True"}]}}]}}))))))

(deftest registry-test
  (testing "the registry composes every scope and stays free of duplicates"
    (is (= (count (registry/all))
           (count (distinct (map :name (registry/all))))))
    (is (every? #(and (:name %) (:requires %) (fn? (:detect %))) (registry/all))))
  (testing "a scope resolves to its detectives, and :all spans them but the opt-in ones"
    (is (seq (registry/for-scope :workloads)))
    (is (seq (registry/for-scope :posture)))
    (let [opt-in (set (map :name (mapcat registry/for-scope registry/opt-in-scopes)))]
      (is (= (- (count (registry/all)) (count opt-in))
             (count (registry/for-scope :all))))
      (is (not-any? opt-in (map :name (registry/for-scope :all))))))
  (testing "a plugin can register detectives into a scope, joining later scans"
    (let [before (count (registry/for-scope :workloads))
          probe {:name "plugin-probe" :description "a plugin detective" :requires [] :detect (fn [_] [])}]
      (registry/register! :workloads [probe])
      (is (= (inc before) (count (registry/for-scope :workloads))))
      (is (some #(= "plugin-probe" (:name %)) (registry/for-scope :all))))))

(deftest stuck-terminating-test
  (let [now (java.time.Instant/parse "2026-07-04T12:00:00Z")
        evidence {:now now
                  "pods" {:items [{:metadata {:namespace "moodle" :name "stuck"
                                              :deletionTimestamp "2026-07-04T11:00:00Z"}}
                                  {:metadata {:namespace "fine" :name "fresh-delete"
                                              :deletionTimestamp "2026-07-04T11:55:00Z"}}
                                  {:metadata {:namespace "fine" :name "alive"}}]}}
        findings (pods/detect-stuck-terminating evidence)]
    (is (= ["moodle/stuck"] (map :component findings)))))

(deftest report-format-test
  (testing "summary counts every severity"
    (is (= {:critical 1 :warning 2 :info 0}
           (detective/summary-of [{:severity :critical} {:severity :warning} {:severity :warning}]))))
  (testing "healthy means nothing critical"
    (is (detective/healthy? [{:severity :warning}]))
    (is (not (detective/healthy? [{:severity :critical}])))))

(deftest run-detectives-test
  (testing "findings are tagged with their detective"
    (let [detectives [{:name "always" :requires ["nothing"]
                       :detect (fn [_] [{:severity :info :component "x" :summary "hello"}])}
                      {:name "empty" :requires ["nothing"]
                       :detect (fn [_] [])}]
          findings (detective/run-detectives detectives {"nothing" {:items []}})]
      (is (= [{:severity :info :component "x" :summary "hello" :detective "always"}]
             findings))))
  (testing "a detective whose required evidence is missing is not run"
    (is (= [] (detective/run-detectives
               [{:name "always" :requires ["nothing"]
                 :detect (fn [_] [{:severity :info :component "x" :summary "hello"}])}]
               {})))))

(deftest when-to-run-test
  (testing "prints the orientation to stderr, indented"
    (let [err (java.io.StringWriter.)]
      (binding [*err* err] (detective/when-to-run! "Reach for this when DNS breaks."))
      (is (clojure.string/includes? (str err) "Reach for this when DNS breaks."))
      (is (clojure.string/includes? (str err) "When this helps"))))
  (testing "a blank or nil orientation prints nothing"
    (let [err (java.io.StringWriter.)]
      (binding [*err* err]
        (detective/when-to-run! nil)
        (detective/when-to-run! "   "))
      (is (= "" (str err))))))

(deftest drillable-subjects-test
  (testing "findings that pin to an object become drill targets, others are dropped"
    (let [findings [{:detective "pods" :component "moodle/web-1" :summary "CrashLoopBackOff"}
                    {:detective "nodes" :component "worker-3" :summary "DiskPressure is active"}
                    {:detective "overcommit" :component "cluster" :summary "namespace overcommits memory"}]
          drillable (detective/drillable-subjects findings)]
      (is (= [(subject/subject "Pod" "moodle" "web-1")
              (subject/subject "Node" nil "worker-3")]
             (map :subject drillable)))
      (is (clojure.string/includes? (:label (first drillable)) "CrashLoopBackOff"))))
  (testing "several findings about the same object collapse to one target"
    (let [findings [{:detective "pods" :component "moodle/web-1" :summary "waiting"}
                    {:detective "pods" :component "moodle/web-1" :summary "restarted 12 times"}]]
      (is (= 1 (count (detective/drillable-subjects findings))))))
  (testing "a finding carrying an explicit :subject (Loki) is drillable straight to the workload"
    (let [findings [{:detective "loki-health" :component "distributor" :summary "component has no ready replicas (0/3)"
                     :subject (subject/subject "Deployment" "loki" "loki-distributor")}]]
      (is (= [(subject/subject "Deployment" "loki" "loki-distributor")]
             (map :subject (detective/drillable-subjects findings)))))))

(deftest roll-up-test
  (testing "identical (severity, summary) findings collapse to one entry with a count"
    (let [findings [{:severity :warning :summary "pod failed" :component "a"}
                    {:severity :warning :summary "pod failed" :component "b"}
                    {:severity :warning :summary "pod failed" :component "c"}
                    {:severity :critical :summary "node down" :component "n1"}]
          rolled (detective/roll-up findings)]
      (is (= 2 (count rolled)))
      (is (= :critical (:severity (first rolled))) "criticals sort first")
      (let [failed (first (filter #(= "pod failed" (:summary %)) rolled))]
        (is (= 3 (:count failed)))
        (is (= ["a" "b" "c"] (:components failed))))))
  (testing "areas are ordered most-severe first"
    (let [findings [{:severity :info :detective "storage" :component "x" :summary "unused"}
                    {:severity :critical :detective "pods" :component "y" :summary "crash"}]]
      (is (= ["pods" "storage"] (map first (detective/areas findings)))))))

(def ^:private sample-detectives
  [{:name "dns-transports" :description "The entry server answers over IPv4 and IPv6" :requires []}
   {:name "dns-nameservers" :description "The zone has redundant nameservers" :requires []}])

(deftest report-shows-what-was-checked-test
  (testing "text report lists every detective's description even when clean"
    (let [out (with-out-str
                (binding [*err* (java.io.StringWriter.)]
                  (detective/report! sample-detectives [] "text")))]
      (is (clojure.string/includes? out "The entry server answers over IPv4 and IPv6"))
      (is (clojure.string/includes? out "The zone has redundant nameservers"))))
  (testing "json report carries a :checked list of what ran"
    (let [out (with-out-str
                (binding [*err* (java.io.StringWriter.)]
                  (detective/report! sample-detectives [] "json")))
          parsed (briko.json/parse-string out {:keys :keyword})]
      (is (= #{"dns-transports" "dns-nameservers"}
             (set (map :name (:checked parsed)))))
      (is (= {:critical 0 :warning 0 :info 0} (:summary parsed)))))
  (testing "text report groups findings by area, worst area first"
    (let [findings [{:severity :info :detective "storage" :component "pvc-1" :summary "unused PVC"}
                    {:severity :critical :detective "pods" :component "web-1" :summary "CrashLoopBackOff"}]
          out (with-out-str
                (binding [*err* (java.io.StringWriter.)]
                  (detective/report! [{:name "pods" :description "Pods are healthy"}
                                      {:name "storage" :description "PVCs are used"}
                                      {:name "nodes" :description "Nodes are Ready"}]
                                     findings "text")))
          pods-at (clojure.string/index-of out "pods (")
          storage-at (clojure.string/index-of out "storage (")]
      (is (and pods-at storage-at (< pods-at storage-at))
          "the area with a critical leads the story")
      (is (clojure.string/includes? out "1 critical, 0 warning, 1 info"))
      (is (clojure.string/includes? out "came back clean: nodes")
          "a detective with no findings is named as a clean check")))

  (testing "edn report carries :checked too, and health follows criticals"
    (let [healthy (binding [*err* (java.io.StringWriter.)]
                    (detective/report! sample-detectives [] "edn"))
          unhealthy (binding [*err* (java.io.StringWriter.)]
                      (detective/report! sample-detectives
                                         [{:severity :critical :component "x" :summary "boom"
                                           :detective "dns-transports"}]
                                         "edn"))]
      (is (true? healthy))
      (is (false? unhealthy)))))

(deftest stuck-namespace-names-what-refuses-test
  (testing "a refused deletion is critical and carries the refusal verbatim"
    (let [findings (namespaces/detect-stuck-namespaces
                    {"namespaces"
                     {:items [{:metadata {:name "old-app" :deletionTimestamp "2026-09-25T09:17:19Z"}
                               :status {:phase "Terminating"
                                        :conditions
                                        [{:type "NamespaceDeletionDiscoveryFailure" :status "False"}
                                         {:type "NamespaceContentRemaining" :status "False"}
                                         {:type "NamespaceDeletionContentFailure" :status "True"
                                          :message "limitranges \"Unknown\" is forbidden: ValidatingAdmissionPolicy denied request"}]}}]}})]
      (is (= 1 (count findings)))
      (is (= :critical (:severity (first findings))))
      (is (= "old-app" (:component (first findings))))
      (is (re-find #"ValidatingAdmissionPolicy" (:hint (first findings))))
      (is (re-find #"2026-09-25T09:17:19Z" (:hint (first findings)))
          "how long it has been stuck"))))

(deftest namespace-deleting-normally-is-quiet-test
  (testing "content still going away is an in-flight deletion, not a fault"
    (is (empty? (namespaces/detect-stuck-namespaces
                 {"namespaces"
                  {:items [{:metadata {:name "going"}
                            :status {:phase "Terminating"
                                     :conditions [{:type "NamespaceContentRemaining" :status "True"
                                                   :message "Some resources are remaining"}]}}]}})))))

(deftest active-namespace-is-quiet-test
  (is (empty? (namespaces/detect-stuck-namespaces
               {"namespaces" {:items [{:metadata {:name "live"} :status {:phase "Active"}}]}}))))

(deftest an-unregistered-scope-is-an-error-not-a-clean-scan-test
  (let [message (detective/no-detectives-message :databases)]
    (is (re-find #":databases scope has no detectives" message))
    (is (re-find #"checked nothing" message)
        "the message says the scan proved nothing, not that the cluster is well")
    (is (re-find #"env\.edn" message)
        "it names the usual cause so the reader can fix it"))
  (is (re-find #"lists no detectives" (detective/no-detectives-message nil))))

(deftest an-empty-registry-scope-resolves-to-nothing-test
  (is (empty? (registry/for-scope :a-scope-nothing-registers))
      "the guard's premise: an unregistered scope yields no detectives"))
