;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns gumshoe.permissions-test
  "gumshoe.permissions reads the kubectl-can-* prerequisites a change's
   code implies off its effect plan and its recorded reads, names the
   effects whose permissions cannot be told, and joins, compares and
   subtracts the derived rows against a declaration."
  (:require [briko.json :as json]
            [clojure.test :refer [deftest is testing]]
            [gumshoe.effect :as effect]
            [gumshoe.permissions :as permissions]))

(defn- rows
  [e]
  (:rows (permissions/effect-permissions e)))

(defn- underived?
  [e]
  (= {:underived e} (permissions/effect-permissions e)))

(deftest patching-verbs-need-patch-on-the-type-they-name
  (is (= [{:key :kubectl-can-patch :type "cronjobs"}]
         (rows (effect/kubectl "ctx" "--namespace=batch" "patch" "cronjobs" "nightly" "-p" "{}"))))
  (is (= [{:key :kubectl-can-patch :type "applications.argoproj.io"}]
         (rows (effect/kubectl "ctx" "-n" "argocd" "annotate" "applications.argoproj.io" "site" "a=b" "--overwrite"))))
  (is (= [{:key :kubectl-can-patch :type "persistentvolumeclaims"}]
         (rows (effect/kubectl "ctx" "label" "persistentvolumeclaims/data" "app.kubernetes.io/managed-by=Helm"))))
  (is (= [{:key :kubectl-can-patch :type "deployment"}]
         (rows (effect/kubectl "ctx" "rollout" "restart" "deployment/web" "-n" "shop"))))
  (is (= [{:key :kubectl-can-patch :type "deployments"}]
         (rows (effect/kubectl "ctx" "set" "image" "deployments/web" "web=nginx:1"))))
  (is (= [{:key :kubectl-can-patch :type "nodes"}] (rows (effect/kubectl "ctx" "cordon" "n1"))))
  (is (= [{:key :kubectl-can-patch :type "nodes"}] (rows (effect/kubectl "ctx" "uncordon" "n1"))))
  (is (= [{:key :kubectl-can-patch :type "nodes"}]
         (rows (effect/kubectl "ctx" "taint" "nodes" "n1" "dedicated=db:NoSchedule-")))))

(deftest a-subresource-is-its-own-type
  (is (= [{:key :kubectl-can-patch :type "clusters.postgresql.cnpg.io/status"}]
         (rows (effect/kubectl "ctx" "patch" "clusters.postgresql.cnpg.io" "pg" "--subresource=status" "-p" "{}"))))
  (is (= [{:key :kubectl-can-patch :type "deployments/scale"}]
         (rows (effect/kubectl "ctx" "-n" "shop" "scale" "deployments/web" "--replicas=3"))))
  (is (= [{:key :kubectl-can-patch :type "nodes"} {:key :kubectl-can-create :type "pods/eviction"}]
         (rows (effect/kubectl "ctx" "drain" "n1" "--ignore-daemonsets")))))

(deftest delete-create-update-exec-and-get-need-their-own-verbs
  (is (= [{:key :kubectl-can-delete :type "secrets"}]
         (rows (effect/kubectl "ctx" "-n" "shop" "delete" "secrets" "a" "b" "--ignore-not-found"))))
  (is (= [{:key :kubectl-can-delete :type "pods"}]
         (rows (effect/kubectl "ctx" "-n" "shop" "delete" "pods" "-l" "app=web")))
      "a call selecting by label still names the type it acts on")
  (is (= [{:key :kubectl-can-delete :type "configmaps"} {:key :kubectl-can-delete :type "secrets"}]
         (rows (effect/kubectl "ctx" "delete" "configmaps,secrets" "-l" "app=web"))))
  (is (= [{:key :kubectl-can-create :type "jobs"}]
         (rows (effect/kubectl "ctx" "-n" "batch" "create" "job" "nightly-x" "--from" "cronjob/nightly"))))
  (is (= [{:key :kubectl-can-create :type "secrets"}]
         (rows (effect/kubectl "ctx" "create" "secret" "generic" "s" "--from-literal=a=b"))))
  (is (= [{:key :kubectl-can-update :type "configmaps"}]
         (rows (effect/kubectl "ctx" "replace" "configmaps" "c"))))
  (is (= [{:key :kubectl-can-exec :type "pods"}]
         (rows (effect/kubectl "ctx" "-n" "db" "exec" "pg-1" "--" "psql" "-c" "delete from t"))))
  (is (= [{:key :kubectl-can-get :type "secrets"}]
         (rows (effect/kubectl "ctx" "get" "secrets" "a"))))
  (is (= [{:key :kubectl-can-exec :type "pods"}]
         (rows (effect/kubectl-stdin "ctx" "select 1;" "-n" "db" "exec" "-i" "pg-1" "--" "psql")))
      "stdin fed to a command is not a manifest")
  (is (underived? (effect/kubectl "ctx" "delete" "-f" "-")) "a delete of what a manifest names"))

(deftest a-raw-api-call-needs-its-verb-on-the-type-of-its-path
  (is (= [{:key :kubectl-can-update :type "namespaces/finalize"}]
         (rows (effect/kubectl-stdin "ctx" "{}" "replace" "--raw" "/api/v1/namespaces/stuck/finalize" "-f" "-"))))
  (is (= [{:key :kubectl-can-create :type "pods/eviction"}]
         (rows (effect/kubectl-stdin "ctx" "{}" "create" "--raw" "/api/v1/namespaces/shop/pods/web-1/eviction" "-f" "-"))))
  (is (= [{:key :kubectl-can-delete :type "nodes"}]
         (rows (effect/kubectl "ctx" "delete" "--raw" "/api/v1/nodes/n1"))))
  (is (underived? (effect/kubectl "ctx" "delete" "--raw" "/healthz"))
      "a path that names no object cannot be told"))

(deftest an-effect-whose-permissions-cannot-be-told-is-underived
  (testing "a manifest names kinds, not the plurals RBAC takes"
    (is (underived? (effect/kubectl-stdin "ctx" (json/write-string {:kind "ConfigMap" :metadata {:name "a"}}) "apply" "-f" "-")))
    (is (underived? (effect/kubectl-stdin "ctx" "kind: Backup\nmetadata:\n  name: b\n" "create" "-f" "-")))
    (is (underived? (effect/kubectl "ctx" "apply" "-f" "manifest.yaml")))
    (is (underived? (effect/kubectl "ctx" "apply" "-k" "overlay"))))
  (testing "a program that calls the API itself"
    (is (underived? (effect/cmd "flux" "suspend" "kustomization" "apps" "-n" "flux-system")))
    (is (underived? (effect/cmd "helm" "rollback" "web" "1" "--namespace=shop")))
    (is (underived? (effect/cmd "cmctl" "renew" "web-tls")))
    (is (underived? (effect/cmd "kubectl-cnpg" "promote" "pg" "2"))))
  (testing "a kubectl verb or generator with no rule"
    (is (underived? (effect/kubectl "ctx" "create" "clusterissuer" "x")))
    (is (underived? (effect/kubectl "ctx" "rollout" "status" "deployment/web")))
    (is (underived? (effect/kubectl "ctx" "port-forward" "pods/web" "8080"))))
  (testing "a patch that names no type"
    (is (underived? (effect/kubectl "ctx" "patch"))))
  (testing "an effect type nobody registered"
    (is (underived? [:no-such-effect-type "x"]))))

(deftest an-effect-outside-the-cluster-needs-no-kubectl-permission
  (is (= [] (rows (effect/note "nothing changes"))))
  (is (= [] (rows (effect/cmd "curl" "-fsS" "https://example.invalid/hook"))))
  (is (= [] (rows [:ssh {:host "db-1"} "systemctl" "restart" "postgresql"]))))

(deftest a-plan-gives-each-type-once-per-key-and-lists-what-it-cannot-tell
  (let [apply-manifest (effect/kubectl-stdin "ctx" "kind: ConfigMap\nmetadata:\n  name: a\n" "apply" "-f" "-")
        plan (effect/plan (effect/kubectl "ctx" "-n" "shop" "delete" "secrets" "a")
                          (effect/kubectl "ctx" "-n" "shop" "patch" "deployments" "web" "-p" "{}")
                          (effect/kubectl "ctx" "-n" "shop" "delete" "secrets" "b")
                          apply-manifest
                          apply-manifest
                          (effect/note "done"))]
    (is (= {:prerequisites {:kubectl-can-delete ["secrets"] :kubectl-can-patch ["deployments"]}
            :underived [apply-manifest]}
           (permissions/plan-prerequisites plan))))
  (is (= {:prerequisites {} :underived []} (permissions/plan-prerequisites nil)))
  (is (= {:prerequisites {:kubectl-can-patch ["nodes"]} :underived []}
         (permissions/plan-prerequisites (effect/kubectl "ctx" "cordon" "n1")))
      "one effect is a plan of one"))

(deftest reads-name-each-type-a-kubectl-get-read-in-first-read-order
  (let [argvs [["kubectl" "--context=ctx" "--request-timeout=10s" "get" "secrets" "-n" "shop" "--output=json"]
               ["kubectl" "--context=ctx" "get" "deployments/web,services" "-n" "shop"]
               ["kubectl" "--context=ctx" "get" "secrets" "a"]
               ["kubectl" "--context=ctx" "get" "--raw" "/apis"]
               ["kubectl" "--context=ctx" "auth" "can-i" "get" "pods"]
               ["kubectl" "--context=ctx" "-n" "shop" "logs" "web-1"]
               ["ssh" "-o" "BatchMode=yes" "--" "db-1" "true"]]]
    (is (= ["secrets" "deployments" "services"] (permissions/read-types argvs)))
    (is (= {:kubectl-can-get ["secrets" "deployments" "services"]} (permissions/read-prerequisites argvs))))
  (is (= ["pods"] (permissions/read-types [["--context=ctx" "get" "pods"]]))
      "an argv may start with kubectl's first argument")
  (is (= {} (permissions/read-prerequisites [])))
  (is (= {} (permissions/read-prerequisites [["kubectl" "get" "--raw" "/api/v1/namespaces/a/secrets/b"]]))))

(deftest covers-takes-a-plural-for-its-group-and-an-if-served-key-for-its-verb
  (let [checklist {:kubectl-can-get ["queues"] :kubectl-can-patch-if-served ["queues.rabbitmq.com"]
                   :kubectl-can-delete ["secrets"]}]
    (is (permissions/covers? checklist {:key :kubectl-can-get :type "queues.rabbitmq.com"}))
    (is (permissions/covers? checklist {:key :kubectl-can-patch :type "queues"}))
    (is (permissions/covers? checklist {:key :kubectl-can-delete :type "secrets"}))
    (is (not (permissions/covers? checklist {:key :kubectl-can-get :type "secrets"}))
        "delete on a type does not cover a read of it")
    (is (not (permissions/covers? {:kubectl-can-get ["queues.rabbitmq.com"]} {:key :kubectl-can-get :type "queues.example.org"}))
        "another group is another type")
    (is (not (permissions/covers? {:kubectl-can-patch ["deployments"]} {:key :kubectl-can-patch :type "deployments/scale"}))
        "a subresource is authorised apart from its resource")
    (is (not (permissions/covers? {:kubectl-can-get-if-served ["x"]} {:key :kubectl-can-create :type "x"})))))

(deftest a-singular-and-its-plural-are-one-resource
  (is (permissions/same-resource? "namespace" "namespaces"))
  (is (permissions/same-resource? "namespaces" "namespace"))
  (is (permissions/same-resource? "ingress" "ingresses.networking.k8s.io"))
  (is (permissions/same-resource? "NetworkPolicy" "networkpolicies"))
  (is (permissions/same-resource? "queues" "queues.rabbitmq.com"))
  (is (not (permissions/same-resource? "ingress" "ingressclasses")))
  (is (not (permissions/same-resource? "namespace" "namespaces/finalize")))
  (is (not (permissions/same-resource? "queue.rabbitmq.com" "queues.example.org")))
  (is (not (permissions/same-resource? "deploy" "deployments"))
      "a short name needs discovery")
  (is (permissions/covers? {:kubectl-can-patch ["namespaces"]} {:key :kubectl-can-patch :type "namespace"})))

(deftest join-adds-only-the-derived-rows-a-declaration-does-not-cover
  (let [declared {:installed-tools ["kubectl"] :kubectl-can-get ["secrets" "queues"]
                  :kubectl-can-patch ["deployments"]}]
    (is (= declared (permissions/join declared {:kubectl-can-get ["secrets" "queues.rabbitmq.com"]}
                                      {:kubectl-can-patch ["deployments"]}))
        "a declaration naming everything comes back unchanged")
    (is (= {:installed-tools ["kubectl"] :kubectl-can-get ["secrets" "queues" "configmaps"]
            :kubectl-can-patch ["deployments"] :kubectl-can-delete ["secrets"]}
           (permissions/join declared {:kubectl-can-get ["configmaps" "secrets"]} {:kubectl-can-delete ["secrets"]})))
    (is (= {:kubectl-can-get-if-served ["resourcesets"]}
           (permissions/join {:kubectl-can-get-if-served ["resourcesets"]} {:kubectl-can-get ["resourcesets"]}))
        "a type declared only where served is not made unconditional")
    (is (= {:kubectl-can-get ["pods"]} (permissions/join nil {:kubectl-can-get ["pods" "pods"]})))))

(deftest missing-names-the-derived-rows-a-checklist-leaves-out
  (is (= [{:key :kubectl-can-get :type "persistentvolumeclaims"} {:key :kubectl-can-patch :type "services"}]
         (permissions/missing {:kubectl-can-patch ["persistentvolumeclaims"]}
                              {:kubectl-can-get ["persistentvolumeclaims"]
                               :kubectl-can-patch ["persistentvolumeclaims" "services"]}))
      "a role that may patch but not get is caught")
  (is (= [] (permissions/missing {:kubectl-can-get ["a"]} {:kubectl-can-get ["a"]})))
  (is (= [] (permissions/missing {} {}))))

(deftest exceptions-keep-only-what-no-derivation-produces
  (let [declared {:installed-tools ["kubectl"]
                  :cluster-capabilities [:rabbitmq]
                  :kubectl-can-get ["secrets" "helmreleases" "queues"]
                  :kubectl-can-get-if-served ["resourcesets"]
                  :kubectl-can-patch ["deployments"]}
        derived {:kubectl-can-get ["secrets" "queues.rabbitmq.com" "resourcesets"]
                 :kubectl-can-patch ["deployments"]}]
    (is (= {:installed-tools ["kubectl"]
            :cluster-capabilities [:rabbitmq]
            :kubectl-can-get ["helmreleases"]
            :kubectl-can-get-if-served ["resourcesets"]}
           (permissions/exceptions declared derived)))
    (testing "the exceptions joined with the derivation cover everything the declaration did"
      (is (empty? (permissions/missing (permissions/join (permissions/exceptions declared derived) derived)
                                       (select-keys declared permissions/derived-keys))))))
  (is (= {} (permissions/exceptions nil {:kubectl-can-get ["a"]}))))
