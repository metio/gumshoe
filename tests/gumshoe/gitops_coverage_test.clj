;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns gumshoe.gitops-coverage-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [gumshoe.detectives.gitops :as gitops]
            [gumshoe.detectives.registry :as registry]
            [gumshoe.reads.result :as result]))

(defn- workload [namespace name & {:keys [labels annotations owners]}]
  {:metadata (cond-> {:namespace namespace :name name :labels (or labels {}) :annotations (or annotations {})}
               owners (assoc :ownerReferences owners))})

(def ^:private flux (workload "apps" "flux-app" :labels {:kustomize.toolkit.fluxcd.io/name "apps"
                                                         :kustomize.toolkit.fluxcd.io/namespace "flux-system"}))

(defn- detect [& {:keys [deployments statefulsets daemonsets cronjobs]}]
  (vec (gitops/detect-unmanaged-workloads {"deployments" {:items (vec deployments)}
                                           "statefulsets" {:items (vec statefulsets)}
                                           "daemonsets" {:items (vec daemonsets)}
                                           "cronjobs" {:items (vec cronjobs)}})))

(deftest managers-are-read-from-their-markers
  (is (= {:kind :gitops :by "Flux Kustomization flux-system/apps"} (gitops/manager flux)))
  (is (= {:kind :gitops :by "Flux HelmRelease flux-system/podinfo"}
         (gitops/manager (workload "a" "b" :labels {:helm.toolkit.fluxcd.io/name "podinfo"
                                                    :helm.toolkit.fluxcd.io/namespace "flux-system"
                                                    :app.kubernetes.io/managed-by "Helm"}
                                   :annotations {:meta.helm.sh/release-name "podinfo"})))
      "a Flux HelmRelease also carries Helm's markers, and counts as GitOps")
  (is (= {:kind :gitops :by "StageSet web"} (gitops/manager (workload "a" "b" :labels {:stages.metio.wtf/name "web"}))))
  (is (= {:kind :gitops :by "Argo CD Application guestbook"}
         (gitops/manager (workload "a" "b" :annotations {:argocd.argoproj.io/tracking-id "guestbook:apps/Deployment:a/b"}))))
  (is (= {:kind :helm :by "Helm release redis"} (gitops/manager (workload "a" "b" :annotations {:meta.helm.sh/release-name "redis"}))))
  (is (= {:kind :helm :by "Helm release redis"}
         (gitops/manager (workload "a" "b" :labels {:app.kubernetes.io/managed-by "Helm" :app.kubernetes.io/instance "redis"}))))
  (is (nil? (gitops/manager (workload "a" "b" :labels {:app.kubernetes.io/instance "guestbook"})))
      "Argo CD's label tracking cannot be told apart from a chart's instance label"))

(deftest a-gitops-cluster-reports-what-it-misses
  (let [findings (detect :deployments [flux (workload "apps" "by-hand")]
                         :statefulsets [(workload "data" "redis" :annotations {:meta.helm.sh/release-name "redis"})])]
    (is (= [{:severity :warning
             :component "apps/by-hand"
             :summary "Deployment is managed by no GitOps controller"
             :hint "it carries no Flux, Argo CD, StageSet or Helm marker, so it was applied by hand - nothing reverts drift, and rebuilding the cluster from its repository leaves it out"}
            {:severity :info
             :component "data/redis"
             :summary "StatefulSet is installed by Helm outside GitOps"
             :hint "Helm release redis - an upgrade or rollback is a manual helm command and nothing reverts drift; move the release into a HelmRelease or an Application"}]
           findings))))

(deftest every-workload-kind-is-covered
  (is (= #{"Deployment is managed by no GitOps controller" "StatefulSet is managed by no GitOps controller"
           "DaemonSet is managed by no GitOps controller" "CronJob is managed by no GitOps controller"}
         (set (map :summary (detect :deployments [flux (workload "a" "d")] :statefulsets [(workload "a" "s")]
                                    :daemonsets [(workload "a" "ds")] :cronjobs [(workload "a" "c")]))))))

(deftest owned-and-kube-system-workloads-are-left-out
  (is (= [] (detect :deployments [flux
                                  (workload "apps" "operated" :owners [{:kind "Cluster" :name "pg"}])
                                  (workload "kube-system" "coredns")]))))

(deftest a-cluster-without-gitops-gets-one-finding
  (let [findings (detect :deployments [(workload "a" "x") (workload "b" "y" :annotations {:meta.helm.sh/release-name "y"})])]
    (is (= 1 (count findings)))
    (is (= {:severity :info :component "cluster" :summary "No workload is managed by a GitOps controller"}
           (select-keys (first findings) [:severity :component :summary])))
    (is (re-find #"none of the 2 " (:hint (first findings))))))

(deftest nothing-to-judge-is-quiet
  (is (= [] (detect)))
  (is (= [] (detect :deployments [(workload "kube-system" "coredns")]))))

(def ^:private unjudged
  {:severity :info :component "cluster" :summary "GitOps coverage could not be judged for every workload type"})

(deftest an-unanswered-workload-read-gives-no-cluster-verdict
  (let [[finding :as findings]
        (gitops/detect-unmanaged-workloads
         {"deployments" nil
          "statefulsets" {:items []}
          "daemonsets" {:items []}
          "cronjobs" {:items [(workload "a" "backup" :annotations {:meta.helm.sh/release-name "backup"})]}})]
    (is (= [unjudged] (map #(select-keys % [:severity :component :summary]) findings)))
    (is (str/starts-with? (str (:hint finding)) "the Deployments read did not answer"))
    (is (str/includes? (str (:hint finding)) "none of the 1 workloads outside kube-system that were read"))))

(deftest an-unanswered-workload-read-keeps-the-findings-of-a-gitops-cluster
  (let [[cluster by-hand :as findings]
        (gitops/detect-unmanaged-workloads
         {"deployments" nil
          "statefulsets" {:items [flux (workload "data" "by-hand")]}
          "daemonsets" {:items []}
          "cronjobs" (result/unread "cronjobs" "forbidden")})]
    (is (= 2 (count findings)))
    (is (= unjudged (select-keys cluster [:severity :component :summary])))
    (is (str/starts-with? (str (:hint cluster)) "the Deployments and CronJobs reads did not answer"))
    (is (not (str/includes? (str (:hint cluster)) "none of the")))
    (is (= {:severity :warning :component "data/by-hand" :summary "StatefulSet is managed by no GitOps controller"}
           (select-keys by-hand [:severity :component :summary])))))

(deftest every-unanswered-workload-read-is-quiet
  (is (= [] (gitops/detect-unmanaged-workloads
             {"deployments" nil "statefulsets" nil "daemonsets" nil "cronjobs" nil}))
      "the check is unread, which the scan reports"))

(deftest joins-the-posture-scope-only
  (testing "posture findings are opt-in"
    (is (some #(= "gitops-coverage" (:name %)) (registry/for-scope :posture)))
    (is (not-any? #(= "gitops-coverage" (:name %)) (registry/for-scope :all)))))
