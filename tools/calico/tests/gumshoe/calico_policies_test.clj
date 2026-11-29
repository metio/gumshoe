;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns gumshoe.calico-policies-test
  "The NetworkPolicies of a namespace per API group: what the reads ask
   kubectl (projectcalico.org/v3 and networking.k8s.io only), the pure
   reading that keeps an unread group apart from an empty one, the detective
   over it, and a property that no kubectl answer turns an unread group into
   an empty one."
  (:require [babashka.fs :as fs]
            [cheshire.core :as json]
            [clojure.edn :as edn]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [gumshoe.calico.policies :as policies]
            [gumshoe.config :as config]
            [gumshoe.detective :as detective]
            [gumshoe.detectives.calico-policies :as calico-policies]
            [gumshoe.runbook :as runbook]
            [gumshoe.shell :as shell]
            [gumshoe.testing.commands :as commands]))

(def ^:private seed 20261129)

(defn- policy
  "A NetworkPolicy item of apiVersion in ns."
  [api-version ns n]
  {:apiVersion api-version :kind "NetworkPolicy" :metadata {:name n :namespace ns}})

(defn- listed
  "kubectl's answer listing items."
  [items]
  {:exit 0 :out (json/generate-string {:apiVersion "v1" :kind "List" :items items}) :err ""})

(def ^:private timeout {:exit 1 :out "" :err "Unable to connect to the server: i/o timeout"})
(def ^:private forbidden {:exit 1 :out "" :err "Error from server (Forbidden): networkpolicies.projectcalico.org is forbidden"})
(defn- no-type [type] {:exit 1 :out "" :err (format "error: the server doesn't have a resource type \"%s\"" type)})
(def ^:private group-not-found
  {:exit 1 :out "" :err "Error from server (NotFound): the server could not find the requested resource"})

(defn- type-of
  "The resource type a kubectl get argv lists, nil for a --raw read."
  [argv]
  (when-not (some #{"--raw"} argv)
    (some #(when (str/starts-with? % "networkpolicies") %) argv)))

(defn- cluster
  "A runner answering each group's list by its type in answers, and each
   discovery path by raw."
  [answers raw]
  (commands/answering
   (fn [& argv]
     (if-let [path (second (drop-while #(not= "--raw" %) argv))]
       (get raw path group-not-found)
       (get answers (type-of argv) timeout)))))

(def ^:private native-type "networkpolicies.v1.networking.k8s.io")
(def ^:private calico-type "networkpolicies.v3.projectcalico.org")

;; --- what is asked ----------------------------------------------------------------

(deftest the-reads-name-each-group-with-its-version-and-nothing-else
  (let [runner (cluster {native-type (listed []) calico-type (listed [])} {})]
    (shell/with-runner runner (policies/read-groups "ctx" :all))
    (is (= #{["kubectl" "--context=ctx" "--request-timeout=30s" "get" native-type "--all-namespaces" "--output=json"]
             ["kubectl" "--context=ctx" "--request-timeout=30s" "get" calico-type "--all-namespaces" "--output=json"]}
           (set (commands/commands runner)))))
  (let [runner (cluster {native-type (listed []) calico-type (listed [])} {})]
    (shell/with-runner runner (policies/read-groups "ctx" "shop"))
    (is (every? #(some #{"--namespace=shop"} %) (commands/commands runner)))))

(deftest no-read-ever-names-the-v1-calico-api-group
  (testing "whatever the cluster answers, including discovery after a missing type"
    (doseq [answers [{native-type (listed []) calico-type (listed [])}
                     {native-type timeout calico-type (no-type calico-type)}
                     {native-type (no-type native-type) calico-type forbidden}]
            raw [{} {"/apis/projectcalico.org" {:exit 0 :out "{\"versions\":[{\"version\":\"v3\"}]}" :err ""}
                     "/apis/projectcalico.org/v3" {:exit 0 :out "{\"resources\":[]}" :err ""}}]]
      (let [runner (cluster answers raw)]
        (shell/with-runner runner (policies/read-groups "ctx" :all))
        (is (seq (commands/commands runner)))
        (is (not-any? (fn [argv] (some #(str/includes? % "crd.projectcalico.org") argv))
                      (commands/commands runner))))))
  (testing "nor does any source file of the tool package"
    (doseq [f (fs/glob "tools/calico" "**.clj")
            :when (not (str/ends-with? (str f) "calico_policies_test.clj"))]
      (is (not (str/includes? (slurp (str f)) "crd.projectcalico.org")) (str f)))))

;; --- the reading ------------------------------------------------------------------

(defn- reading
  "The by-namespace reading of a scripted cluster."
  ([answers] (reading answers {} nil))
  ([answers raw namespaces]
   (policies/by-namespace (shell/with-runner (cluster answers raw) (policies/read-groups "ctx" :all))
                          namespaces)))

(deftest each-group-is-reported-apart-per-namespace
  (let [r (reading {native-type (listed [(policy "networking.k8s.io/v1" "shop" "allow-web")
                                         (policy "networking.k8s.io/v1" "shop" "default-deny")
                                         (policy "networking.k8s.io/v1" "blog" "allow-all")])
                    calico-type (listed [(policy "projectcalico.org/v3" "shop" "web-ingress")])})]
    (is (= {"blog" {:native {:state :present :names ["allow-all"]}
                    :calico {:state :absent :names []}}
            "shop" {:native {:state :present :names ["allow-web" "default-deny"]}
                    :calico {:state :present :names ["web-ingress"]}}}
           r))
    (is (policies/mixed? (get r "shop")))
    (is (not (policies/mixed? (get r "blog"))))
    (is (= [] (policies/unread (get r "shop"))))))

(deftest a-group-whose-read-did-not-answer-is-unread-never-empty
  (let [r (reading {native-type (listed [(policy "networking.k8s.io/v1" "shop" "allow-web")])
                    calico-type timeout})]
    (is (= :unread (get-in r ["shop" :calico :state])))
    (is (str/includes? (get-in r ["shop" :calico :reason]) "i/o timeout"))
    (is (nil? (get-in r ["shop" :calico :names])))
    (is (= ["projectcalico.org/v3"] (policies/unread (get r "shop"))))
    (is (not (policies/mixed? (get r "shop"))))))

(deftest a-namespace-asked-for-is-reported-even-without-policies
  (is (= {"empty" {:native {:state :absent :names []} :calico {:state :absent :names []}}}
         (reading {native-type (listed []) calico-type (listed [])} {} ["empty"]))))

(deftest a-cluster-without-calico-v3-reads-absent-only-when-discovery-confirms-it
  (testing "the group is not served"
    (is (= {:state :absent :names [] :unserved true}
           (get-in (reading {native-type (listed []) calico-type (no-type calico-type)}
                            {"/apis/projectcalico.org" group-not-found} ["shop"])
                   ["shop" :calico]))))
  (testing "discovery did not answer"
    (is (= :unread (get-in (reading {native-type (listed []) calico-type (no-type calico-type)}
                                    {"/apis/projectcalico.org" timeout} ["shop"])
                           ["shop" :calico :state]))))
  (testing "the group lists networkpolicies in a version other than v3"
    (is (= :unread (get-in (reading {native-type (listed []) calico-type (no-type calico-type)}
                                    {"/apis/projectcalico.org" {:exit 0 :out "{\"versions\":[{\"version\":\"v4\"}]}" :err ""}
                                     "/apis/projectcalico.org/v4" {:exit 0 :out "{\"resources\":[{\"name\":\"networkpolicies\"}]}" :err ""}}
                                    ["shop"])
                           ["shop" :calico :state])))))

(deftest rows-and-the-table-print-each-group
  (let [rows (policies/rows (reading {native-type (listed [(policy "networking.k8s.io/v1" "shop" "a")])
                                      calico-type timeout}))]
    (is (= [{:namespace "shop" :native {:state :present :names ["a"]}
             :calico {:state :unread :reason "the read did not answer: Unable to connect to the server: i/o timeout"}}]
           rows))
    (is (= ["shop" "a" "(unread)"] (map (fn [[_ f]] (f (first rows))) (policies/table-columns))))
    (is (= ["NAMESPACE" "NETWORKING.K8S.IO" "PROJECTCALICO.ORG/V3"] (map first (policies/table-columns))))))

;; --- property: an unread group never reads as empty ---------------------------------

(def ^:private gen-answer
  (gen/one-of [(gen/return timeout)
               (gen/return forbidden)
               (gen/return {:exit 0 :out "not json" :err ""})
               (gen/return {:exit 0 :out "{\"kind\":\"List\"}" :err ""})
               (gen/fmap (fn [names] (listed (map #(policy "x/v1" "shop" %) names)))
                         (gen/vector (gen/elements ["a" "b" "c"]) 0 3))]))

(def ^:private unread-is-never-empty
  (prop/for-all [native gen-answer calico gen-answer]
    (let [r (get (reading {native-type native calico-type calico} {} ["shop"]) "shop")
          answered? (fn [a] (and (zero? (:exit a)) (str/includes? (:out a) "\"items\"")))]
      (every? (fn [[k a]]
                (let [{:keys [state names]} (get r k)]
                  (if (answered? a)
                    (and (#{:present :absent} state) (vector? names))
                    (and (= :unread state) (nil? names)))))
              [[:native native] [:calico calico]]))))

(deftest no-kubectl-answer-turns-an-unread-group-into-an-empty-one
  (let [r (tc/quick-check 300 unread-is-never-empty :seed seed)]
    (is (:pass? r) (pr-str (select-keys r [:shrunk :fail])))))

;; --- the detective ----------------------------------------------------------------

(defn- findings
  "What the detective reports over a scripted cluster, through the engine."
  [answers namespaces]
  (let [results (shell/with-runner (cluster answers {}) (policies/read-groups "ctx" :all))
        evidence (calico-policies/evidence-of results namespaces)]
    (detective/run-detectives (detective/mark-unread calico-policies/detectives evidence) evidence)))

(deftest the-detective-names-each-namespace-and-each-unread-group
  (let [fs (findings {native-type (listed [(policy "networking.k8s.io/v1" "shop" "a")])
                      calico-type (listed [(policy "projectcalico.org/v3" "shop" "b")])}
                     nil)]
    (is (= [{:severity :info :component "Namespace shop"
             :summary "NetworkPolicies: 1 networking.k8s.io, 1 projectcalico.org/v3 - both groups enforce side by side"
             :hint "networking.k8s.io: a; projectcalico.org/v3: b"}]
           (map #(dissoc % :detective) fs))))
  (let [fs (findings {native-type (listed [(policy "networking.k8s.io/v1" "shop" "a")]) calico-type forbidden} nil)]
    (is (= [:critical :info] (map :severity fs)))
    (is (= "projectcalico.org/v3" (:component (first fs))))
    (is (= "NetworkPolicies: 1 networking.k8s.io, projectcalico.org/v3 unread" (:summary (second fs))))))

(deftest the-detective-is-unread-when-neither-group-answered
  (let [evidence (calico-policies/evidence-of (shell/with-runner (cluster {} {}) (policies/read-groups "ctx" :all)) nil)
        checked (detective/mark-unread calico-policies/detectives evidence)]
    (is (every? :unread checked))
    (is (= [:critical :critical] (map :severity (detective/run-detectives checked evidence))))))

;; --- the book ---------------------------------------------------------------------

(defn- run-book
  "Runs the policies book's action with opts against a scripted cluster
   whose current context is ctx; {:result :report :commands}."
  [answers opts]
  (let [{:keys [action]} (binding [runbook/*loading* true]
                           (load-file "tools/calico/runbooks/policies.clj"))
        runner (commands/answering
                (fn [& argv]
                  (cond
                    (some #{"current-context"} argv) {:exit 0 :out "ctx\n" :err ""}
                    (some #{"--raw"} argv) group-not-found
                    :else (get answers (type-of argv) timeout))))
        result (atom nil)
        out (with-redefs-fn {#'detective/interactive? (constantly false)
                             #'config/env-value (fn [& _] nil)
                             #'config/active-config (constantly nil)}
              (fn []
                (binding [*err* (java.io.StringWriter.)
                          shell/*runner* runner]
                  (with-out-str (reset! result (action (assoc opts :output "edn") nil))))))]
    {:result @result :report (edn/read-string out) :commands (commands/commands runner)}))

(deftest the-book-reports-the-reading-per-namespace
  (let [{:keys [result report commands]}
        (run-book {native-type (listed [(policy "networking.k8s.io/v1" "shop" "a")])
                   calico-type (listed [(policy "projectcalico.org/v3" "shop" "b")])}
                  {})]
    (is (true? result))
    (is (= [{:namespace "shop" :native {:state :present :names ["a"]} :calico {:state :present :names ["b"]}}]
           (:namespaces report)))
    (is (= ["Namespace shop"] (map :component (:findings report))))
    (is (some #(some #{"--all-namespaces"} %) commands))
    (is (not-any? (fn [argv] (some #(str/includes? % "crd.projectcalico.org") argv)) commands))))

(deftest the-book-reads-one-namespace-when-asked
  (let [{:keys [report commands]} (run-book {native-type (listed []) calico-type (listed [])} {:namespace "empty"})]
    (is (= [{:namespace "empty" :native {:state :absent :names []} :calico {:state :absent :names []}}]
           (:namespaces report)))
    (is (every? #(some #{"--namespace=empty"} %) (filter type-of commands)))))

(deftest the-book-fails-when-neither-group-answered
  (let [{:keys [result report]} (run-book {} {})]
    (is (false? result))
    (is (true? (:unread (first (:checked report)))))
    (is (= [:critical :critical] (map :severity (:findings report))))))
