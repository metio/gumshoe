;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns gumshoe.touches-test
  "A change spec declares the fixed objects its effect patches and deletes
   as :touches data; gumshoe validates the declaration, derives the
   kubectl-can-* checklist from it wherever a book assembles one, and
   gumshoe.testing.plan holds the effect plan to it."
  (:require [cheshire.core :as json]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [gumshoe.change :as change]
            [gumshoe.effect :as effect]
            [gumshoe.mutation :as mutation]
            [gumshoe.playbook :as playbook]
            [gumshoe.runbook :as runbook]
            [gumshoe.shell :as shell]
            [gumshoe.testing.commands :as commands]
            [gumshoe.testing.plan :as plan]
            [gumshoe.touches :as touches]))

(def ^:private declaration
  {:patch [{:type "persistentvolumeclaims" :name "data"}
           {:type "queues.rabbitmq.com" :name "events" :if-served true}
           {:type "persistentvolumeclaims" :name "cache"}]
   :delete [{:type "configmaps" :namespace "shop" :name "legacy"}]})

;; --- the declaration -----------------------------------------------------------------

(deftest a-declaration-of-refs-under-patch-and-delete-is-valid
  (is (= [] (touches/problems declaration)))
  (is (= [] (touches/problems nil)) "a spec without :touches declares nothing")
  (is (= [] (touches/problems {:patch [] :delete '()})))
  (is (= [] (touches/problems {:delete [{:type "configmaps" :name "a" :if-served false}]}))))

(deftest a-declaration-that-is-not-one-is-refused-naming-each-defect
  (testing "not a map"
    (is (= [":touches is [], not a map of :delete and :patch to the refs the effect acts on"]
           (touches/problems []))))
  (testing "a verb no declaration lists refs under"
    (is (= [":touches names the verb :annotate, and a declaration lists refs under :delete or :patch"]
           (touches/problems {:annotate [{:type "pods" :name "a"}]}))))
  (testing "refs that are not a list"
    (is (= [":touches :patch is {:type \"pods\", :name \"a\"}, not a vector of refs"]
           (touches/problems {:patch {:type "pods" :name "a"}}))))
  (testing "a ref that is not a map"
    (is (= [":touches :delete 0 is \"pods/a\", not a ref {:type .. :name ..}"]
           (touches/problems {:delete ["pods/a"]}))))
  (testing "every defect of one ref, each named"
    (is (= [":touches :patch 1 names :kind, and a ref takes only :if-served, :name, :namespace, :type"
            ":touches :patch 1 has :type nil, and a ref names its resource type as a string (\"secrets\", \"queues.rabbitmq.com\")"
            ":touches :patch 1 has :name \" \", and a ref names a fixed object by a non-blank string"
            ":touches :patch 1 has :namespace \"\" - name it as a non-blank string, or leave it out for the namespace the change acts on"
            ":touches :patch 1 has :if-served \"yes\", not true or false"]
           (touches/problems {:patch [{:type "pods" :name "a"}
                                      {:kind "Pod" :name " " :namespace "" :if-served "yes"}]}))))
  (testing "a type or name holding whitespace is no fixed ref"
    (is (= 2 (count (touches/problems {:patch [{:type "pods x" :name "a b"}]})))))
  (testing "a function is not data"
    (is (= 1 (count (touches/problems {:patch (fn [_] [])}))))))

(def ^:private untrusted
  "Arbitrary EDN of the shapes a declaration is made of, nested a few deep."
  (gen/recursive-gen (fn [inner] (gen/one-of [(gen/vector inner 0 4)
                                              (gen/map (gen/elements [:patch :delete :type :name :namespace :if-served :x])
                                                       inner {:max-elements 4})]))
                     (gen/one-of [gen/string gen/keyword gen/boolean gen/small-integer (gen/return nil)])))

(deftest problems-judges-any-value-without-throwing
  (let [result (tc/quick-check 300 (prop/for-all [x untrusted]
                                     (let [found (touches/problems x)]
                                       (and (vector? found) (every? string? found))))
                               :seed 20261129)]
    (is (:pass? result) (pr-str (:shrunk result)))))

;; --- the checklist it derives --------------------------------------------------------

(deftest the-checklist-names-each-type-under-the-permission-its-verb-needs
  (is (= {:kubectl-can-patch ["persistentvolumeclaims"]
          :kubectl-can-patch-if-served ["queues.rabbitmq.com"]
          :kubectl-can-delete ["configmaps"]}
         (touches/prerequisites declaration)))
  (is (= {} (touches/prerequisites nil))))

(deftest the-checklist-joins-the-spec-s-own-prerequisites
  (is (= {:installed-tools ["kubectl"]
          :kubectl-can-patch ["secrets" "persistentvolumeclaims"]
          :kubectl-can-patch-if-served ["queues.rabbitmq.com"]
          :kubectl-can-delete ["configmaps"]}
         (touches/checklist {:prerequisites {:installed-tools ["kubectl"] :kubectl-can-patch ["secrets"]}
                             :touches declaration})))
  (is (= {:kubectl-can-get ["pods"]} (touches/checklist {:prerequisites {:kubectl-can-get ["pods"]}})))
  (is (nil? (touches/checklist {})) "a spec without either keeps none"))

(def ^:private valid-ref
  (gen/let [type (gen/elements ["pods" "secrets" "queues.rabbitmq.com" "widgets.example.org"])
            name (gen/elements ["a" "b" "c"])
            served gen/boolean]
    (cond-> {:type type :name name} served (assoc :if-served true))))

(def ^:private valid-declaration
  (gen/map (gen/elements [:patch :delete]) (gen/vector valid-ref 0 5)))

(deftest every-declared-ref-is-covered-by-the-derived-checklist
  (let [result (tc/quick-check 200
                               (prop/for-all [d valid-declaration]
                                 (let [derived (touches/prerequisites d)]
                                   (and (empty? (touches/problems d))
                                        (every? (fn [[verb refs]]
                                                  (every? #(some #{(:type %)} (get derived (touches/permission-key verb %)))
                                                          refs))
                                                d))))
                               :seed 20261129)]
    (is (:pass? result) (pr-str (:shrunk result)))))

(deftest join-keeps-each-ref-once-per-verb
  (is (= {:patch [{:type "pods" :name "a"} {:type "pods" :name "b"}]
          :delete [{:type "secrets" :name "s"}]}
         (touches/join {:patch [{:type "pods" :name "a"}]}
                       {:patch [{:type "pods" :name "b"} {:type "pods" :name "a"}]
                        :delete [{:type "secrets" :name "s"}]}))))

(deftest a-declared-ref-matches-by-name-plural-and-its-namespace
  (is (= "queues" (touches/plural "queues.rabbitmq.com")))
  (is (= "deployments" (touches/plural "Deployments/scale")))
  (is (touches/declares? declaration :patch {:type "persistentvolumeclaims" :namespace "any" :name "data"})
      "a ref without a namespace stands for its object in any namespace")
  (is (touches/declares? declaration :patch {:type "queues" :namespace "shop" :name "events"})
      "plural and plural.group are one type")
  (is (touches/declares? declaration :delete {:type "configmaps" :namespace "shop" :name "legacy"}))
  (is (not (touches/declares? declaration :delete {:type "configmaps" :namespace "other" :name "legacy"})))
  (is (not (touches/declares? declaration :delete {:type "persistentvolumeclaims" :namespace "shop" :name "data"}))
      "a ref declared for patch is not declared for delete")
  (is (not (touches/declares? declaration :patch {:type "secrets" :namespace "shop" :name "data"}))))

;; --- where gumshoe assembles a checklist ---------------------------------------------

(def ^:private spec
  {:description "Stamps the volume claims of a namespace"
   :select {:mode :one :label "Namespace" :candidates (constantly ["shop"])}
   :confirm {:action "stamp the claims" :destructive? false}
   :prerequisites {:installed-tools ["kubectl"]}
   :touches {:patch [{:type "persistentvolumeclaims" :name "data"}
                     {:type "persistentvolumeclaims" :name "cache"}]}
   :items (fn [{:keys [target]}] [(str target "/data") (str target "/cache")])
   :effect (fn [{:keys [context target]}]
             (effect/plan (effect/kubectl context "-n" target "annotate" "persistentvolumeclaims" "data" "stamp=yes")
                          (effect/kubectl context "-n" target "annotate" "persistentvolumeclaims" "cache" "stamp=yes")))
   :no-verify "a test"})

(deftest normalize-joins-the-derived-checklist-into-the-prerequisites
  (let [normalized (change/normalize spec)]
    (is (= {:installed-tools ["kubectl"] :kubectl-can-patch ["persistentvolumeclaims"]}
           (:prerequisites normalized)))
    (is (= (:touches spec) (:touches normalized)) ":touches stays on the canonical map")
    (is (= normalized (change/normalize normalized)) "normalize stays idempotent")))

(deftest a-spec-with-touches-and-no-prerequisites-gets-the-derived-ones
  (is (= {:kubectl-can-delete ["configmaps"]}
         (:prerequisites (change/normalize (-> spec
                                               (dissoc :prerequisites)
                                               (assoc :touches {:delete [{:type "configmaps" :name "a"}]})))))))

(deftest normalize-refuses-a-declaration-that-is-not-one
  (let [e (try (change/normalize (assoc spec :touches {:patch [{:type "pods"}]})) nil
               (catch clojure.lang.ExceptionInfo e e))]
    (is (change/invalid? e))
    (is (= (str "the spec's :touches is not a declaration of the objects its effect acts on: "
                ":touches :patch 0 has :name nil, and a ref names a fixed object by a non-blank string")
           (ex-message e)))))

(deftest compose-joins-the-declarations-of-its-parts
  (let [composed (change/compose {:touches {:patch [{:type "pods" :name "a"}]}}
                                 {:touches {:patch [{:type "pods" :name "a"}] :delete [{:type "secrets" :name "s"}]}
                                  :prerequisites {:kubectl-can-get ["pods"]}})]
    (is (= {:patch [{:type "pods" :name "a"}] :delete [{:type "secrets" :name "s"}]} (:touches composed)))
    (is (= {:kubectl-can-patch ["pods"] :kubectl-can-get ["pods"] :kubectl-can-delete ["secrets"]}
           (:prerequisites composed)))))

(deftest the-book-of-a-spec-checks-the-derived-permissions
  (let [config (binding [runbook/*loading* true] (mutation/book spec))]
    (is (= ["persistentvolumeclaims"] (get-in config [:prerequisites :kubectl-can-patch])))
    (is (some #{["patch" "persistentvolumeclaims"]} (runbook/permission-checks (:prerequisites config))))))

(deftest a-playbook-checks-the-derived-permissions-of-its-steps
  (is (= {:installed-tools ["kubectl"]
          :kubectl-can-patch ["persistentvolumeclaims"]
          :kubectl-can-delete ["configmaps"]}
         (playbook/all-prerequisites {:prerequisites {:kubectl-can-delete ["configmaps"]}
                                      :steps [(dissoc spec :select)
                                              {:pause "a human acts"}]}))))

;; --- the effect is held to the declaration -------------------------------------------

(defn- checked
  "plan/check of spec against a cluster that answers nothing, for the
   namespace shop."
  [spec]
  (shell/with-runner (commands/answering (fn [& _] {:exit 1 :out "" :err "unexpected"}))
    (plan/check spec {:target "shop"})))

(deftest an-effect-within-its-declaration-passes
  (let [{:keys [ok? undeclared]} (checked spec)]
    (is ok?)
    (is (= [] undeclared))))

(deftest an-effect-patching-an-object-the-declaration-leaves-out-fails-and-names-it
  (let [narrow (assoc spec :touches {:patch [{:type "persistentvolumeclaims" :name "data"}]})
        {:keys [ok? undeclared failure]} (checked narrow)]
    (is (not ok?))
    (is (= [{:verb :patch :ref {:type "persistentvolumeclaims" :namespace "shop" :name "cache"}}] undeclared))
    (is (= ["the effect plan patches or deletes objects the spec's :touches does not declare, so its derived checklist misses them:"
            "  patch persistentvolumeclaims shop/cache"]
           failure))))

(deftest a-delete-must-be-declared-under-delete
  (let [deleting (assoc spec :effect (fn [{:keys [context target]}]
                                       (effect/plan (effect/kubectl context "-n" target "annotate" "persistentvolumeclaims" "data" "stamp=yes")
                                                    (effect/kubectl context "-n" target "delete" "persistentvolumeclaims" "cache"))))
        {:keys [undeclared]} (checked deleting)]
    (is (= [{:verb :delete :ref {:type "persistentvolumeclaims" :namespace "shop" :name "cache"}}] undeclared)
        "a ref declared for patch does not cover a delete")))

(deftest a-spec-without-a-declaration-is-not-held-to-one
  (let [{:keys [ok? undeclared]} (checked (dissoc spec :touches))]
    (is ok?)
    (is (nil? undeclared))))

(deftest the-verbs-a-declaration-describes
  (is (= :patch (plan/declared-verb (effect/kubectl "ctx" "-n" "a" "patch" "pods" "p" "--type=merge" "-p" "{}"))))
  (is (= :patch (plan/declared-verb (effect/kubectl "ctx" "label" "nodes" "n1" "a=b"))))
  (is (= :delete (plan/declared-verb (effect/kubectl "ctx" "delete" "pods" "p"))))
  (is (nil? (plan/declared-verb (effect/kubectl "ctx" "cordon" "n1"))))
  (is (nil? (plan/declared-verb (effect/kubectl-stdin "ctx" (json/generate-string {}) "apply" "-f" "-"))))
  (is (nil? (plan/declared-verb (effect/note "nothing")))))

;; --- the checklist covers the declaration --------------------------------------------

(deftest a-checklist-entry-names-a-type-by-its-plural-or-plural-group
  (is (touches/same-type? "queues" "queues.rabbitmq.com"))
  (is (touches/same-type? "queues.rabbitmq.com" "queues"))
  (is (touches/same-type? "queues.rabbitmq.com" "queues.rabbitmq.com"))
  (is (touches/same-type? "Secrets" "secrets") "kubectl takes a resource in any case")
  (is (not (touches/same-type? "queues.other.io" "queues.rabbitmq.com")) "two groups are two types")
  (is (not (touches/same-type? "deployments" "deployments/scale")) "RBAC authorises a subresource apart")
  (is (touches/same-type? "deployments.apps/scale" "deployments/scale"))
  (is (not (touches/same-type? "secret" "secrets")) "a singular is no plural"))

(deftest a-checklist-covers-a-ref-under-the-permission-its-verb-needs
  (let [served {:type "queues.rabbitmq.com" :name "events" :if-served true}
        claim {:type "persistentvolumeclaims" :name "data"}]
    (is (touches/covers? {:kubectl-can-patch ["persistentvolumeclaims"]} :patch claim))
    (is (not (touches/covers? {:kubectl-can-delete ["persistentvolumeclaims"]} :patch claim))
        "a delete permission does not cover a patch")
    (is (not (touches/covers? {:kubectl-can-patch-if-served ["persistentvolumeclaims"]} :patch claim))
        "a check that passes where the type is not served asks less than the ref needs")
    (is (touches/covers? {:kubectl-can-patch-if-served ["queues"]} :patch served))
    (is (touches/covers? {:kubectl-can-patch ["queues.rabbitmq.com"]} :patch served)
        "the unconditional permission asks more, and covers a ref marked :if-served")
    (is (= [{:verb :delete :ref {:type "configmaps" :namespace "shop" :name "legacy"}}
            {:verb :patch :ref claim}]
           (touches/uncovered {:patch [claim served] :delete [{:type "configmaps" :namespace "shop" :name "legacy"}]}
                              {:kubectl-can-patch ["queues"]})))))

(deftest the-derived-checklist-covers-every-declaration
  (let [result (tc/quick-check 200
                               (prop/for-all [d valid-declaration]
                                 (empty? (touches/uncovered d (touches/prerequisites d))))
                               :seed 20261129)]
    (is (:pass? result) (pr-str (:shrunk result)))))

(deftest an-empty-checklist-leaves-every-declared-ref-uncovered
  (let [result (tc/quick-check 200
                               (prop/for-all [d valid-declaration]
                                 (= (reduce + (map count (vals d)))
                                    (count (touches/uncovered d {}))))
                               :seed 20261129)]
    (is (:pass? result) (pr-str (:shrunk result)))))
