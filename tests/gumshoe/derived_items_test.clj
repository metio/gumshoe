;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns gumshoe.derived-items-test
  "A change's confirmation lists the objects its plan touches, derived from
   the plan, so the one list the operator decides on cannot drift from the
   effect that runs. :items extend those lines, or replace them under
   :items-mode :replace."
  (:require [babashka.process :as process]
            [briko.text :as text]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [gumshoe.change :as change]
            [gumshoe.effect :as effect]
            [gumshoe.flow :as flow]
            [gumshoe.interact :as interact]
            [gumshoe.kubectl :as kubectl]
            [gumshoe.mutation :as mutation]
            [gumshoe.touched :as touched]))

;; --- gumshoe.touched ------------------------------------------------------------------

(deftest the-verb-of-each-kind-of-effect
  (is (= "delete" (touched/verb [:kubectl "ctx" "-n" "shop" "delete" "secrets" "a"])))
  (is (= "patch" (touched/verb [:kubectl "ctx" "--namespace=shop" "patch" "deployment" "web" "-p" "{}"])))
  (is (= "rollout restart" (touched/verb [:kubectl "ctx" "rollout" "restart" "deployment/web"])))
  (is (= "cordon" (touched/verb [:kubectl "ctx" "cordon" "n1"])))
  (is (= "apply" (touched/verb [:kubectl-stdin "ctx" "{}" "apply" "-f" "-"])))
  (is (= "cnpg promote" (touched/verb [:kubectl-plugin "ctx" "cnpg" "promote" "db" "db-2"])))
  (is (= "cnpg restart" (touched/verb [:cmd "kubectl-cnpg" "restart" "db"])))
  (is (= "flux suspend" (touched/verb [:cmd "flux" "suspend" "helmrelease" "web" "-n" "shop"])))
  (is (= "helm rollback" (touched/verb [:cmd "helm" "rollback" "web" "3" "-n" "shop"])))
  (is (= "ssh" (touched/verb [:ssh {:host "leaf-1"} "bridge" "fdb" "del"])))
  (is (nil? (touched/verb [:note "x"])))
  (is (= "merge-instance" (touched/verb [:merge-instance "dir" "path" {}]))))

(deftest one-line-per-touched-object-naming-the-verb
  (is (= ["delete secrets shop/a"] (touched/effect-lines [:kubectl "ctx" "-n" "shop" "delete" "secrets" "a"])))
  (is (= ["delete secrets shop/a" "delete secrets shop/b"]
         (touched/effect-lines [:kubectl "ctx" "-n" "shop" "delete" "secrets" "a" "b"])))
  (is (= ["cordon nodes n1"] (touched/effect-lines [:kubectl "ctx" "cordon" "n1"])))
  (is (= ["helm rollback helm-release shop/web"] (touched/effect-lines [:cmd "helm" "rollback" "web" "3" "-n" "shop"])))
  (is (= ["ssh host leaf-1"] (touched/effect-lines [:ssh {:host "leaf-1"} "bridge" "fdb" "del"]))))

(deftest an-effect-whose-objects-cannot-be-told-is-its-description
  (doseq [[why e] [["a delete by selector" [:kubectl "ctx" "-n" "shop" "delete" "pods" "--selector=app=web"]]
                   ["an apply of a file" [:kubectl "ctx" "apply" "-f" "manifest.yaml"]]
                   ["a create by generateName" [:kubectl-stdin "ctx" "{\"kind\":\"Job\",\"metadata\":{\"generateName\":\"x-\"}}" "create" "-f" "-"]]
                   ["another command" [:cmd "rotate-secret" "shop" "a"]]
                   ["an effect type nobody registered" [:no-such-effect-type "a"]]]]
    (testing why
      (is (= [(effect/describe e)] (touched/effect-lines e)))
      (is (seq (first (touched/effect-lines e))) "never silently nothing"))))

(deftest a-note-adds-no-line
  (is (= [] (touched/effect-lines [:note "this changes nothing"]))))

(deftest lines-keep-plan-order-and-name-each-line-once
  (let [plan [[:kubectl "ctx" "-n" "shop" "delete" "secrets" "b"]
              [:note "between"]
              [:kubectl "ctx" "-n" "shop" "delete" "secrets" "a"]
              [:kubectl "ctx" "-n" "shop" "delete" "secrets" "b"]]]
    (is (= ["delete secrets shop/b" "delete secrets shop/a"] (touched/lines plan)))))

(deftest lines-of-nothing
  (is (= [] (touched/lines nil)))
  (is (= [] (touched/lines [[:note "only notes"]])))
  (is (= [] (touched/lines {:not "a plan"})) "flow refuses a non-plan before the confirmation"))

(deftest a-caller-can-name-what-an-effect-touches
  (let [e [:cmd "rotate-secret" "shop" "a"]
        touches (fn [[op _ ns name]] (when (= :cmd op) [{:type "secrets" :namespace ns :name name}]))]
    (is (= ["rotate-secret secrets shop/a"] (touched/effect-lines e touches)))))

;; --- what the confirmation lists ------------------------------------------------------

(deftest confirmation-items-by-mode
  (let [derived ["delete secrets shop/a" "delete secrets shop/b"]
        picks ["shop"]]
    (testing "no :items: the derived lines"
      (is (= derived (mutation/confirmation-items {:derived derived :picks picks}))))
    (testing "no :items and nothing derived: the picks"
      (is (= picks (mutation/confirmation-items {:derived [] :picks picks}))))
    (testing "no :items: a pick the derived lines do not contain follows them"
      (is (= ["patch deployments shop/web" "deployments shop/web example.com/cleanup"]
             (mutation/confirmation-items {:derived ["patch deployments shop/web"]
                                           :picks ["deployments shop/web example.com/cleanup"]})))
      (is (= ["cnpg promote clusters.postgresql.cnpg.io db/pg" "db/pg 2"]
             (mutation/confirmation-items {:derived ["cnpg promote clusters.postgresql.cnpg.io db/pg"] :picks ["db/pg 2"]})))
      (is (= ["cordon nodes n1" "cordon nodes n2"]
             (mutation/confirmation-items {:derived ["cordon nodes n1" "cordon nodes n2"] :picks ["n1" "n2"]}))
          "picks the derived lines name are not repeated"))
    (testing "a derived line the declared items repeat is listed once, where they put it"
      (is (= ["exec pods shop/web-0" "shop" "delete secrets shop/a"]
             (mutation/confirmation-items {:derived ["exec pods shop/web-0" "delete secrets shop/a"]
                                           :declared ["shop" "delete secrets shop/a"]}))))
    (testing ":replace keeps a repeat the declared items carry"
      (is (= ["x" "x"] (mutation/confirmation-items {:derived ["x"] :declared ["x" "x"] :mode :replace}))))
    (testing "declared :items never bring the picks back"
      (is (= ["delete secrets shop/a" "x"]
             (mutation/confirmation-items {:derived ["delete secrets shop/a"] :declared ["x"] :picks ["not named"]}))))
    (testing ":items extend: derived first, then the items"
      (is (= (conj derived "the volumes survive")
             (mutation/confirmation-items {:derived derived :declared ["the volumes survive"] :picks picks})))
      (is (= (conj derived "the volumes survive")
             (mutation/confirmation-items {:derived derived :declared ["the volumes survive"] :mode :extend :picks picks}))))
    (testing ":items with nothing derived: the items alone, never the picks"
      (is (= ["x"] (mutation/confirmation-items {:derived [] :declared ["x"] :picks picks}))))
    (testing ":items-mode :replace: exactly the items"
      (is (= ["host: web" "secret: password"]
             (mutation/confirmation-items {:derived derived :declared ["host: web" "secret: password"] :mode :replace :picks picks})))
      (is (= [] (mutation/confirmation-items {:derived derived :declared [] :mode :replace :picks picks}))))))

;; --- :items-mode in a spec ------------------------------------------------------------

(def ^:private base
  {:description "Deletes two secrets"
   :select {:mode :one :label "Namespace" :candidates (constantly ["shop"])}
   :confirm {:action "delete two secrets" :destructive? true}
   :prerequisites {}
   :no-guard "a test"
   :no-verify "a test"
   :effect (fn [{:keys [context]}]
             (effect/plan (effect/kubectl context "-n" "shop" "delete" "secrets" "a")
                          (effect/kubectl context "-n" "shop" "delete" "secrets" "b")))})

(defn- refused
  [spec]
  (try (change/normalize spec) nil
       (catch clojure.lang.ExceptionInfo e (when (change/invalid? e) (ex-message e)))))

(deftest items-mode-is-extend-or-replace
  (is (nil? (refused (assoc base :items (constantly ["x"]) :items-mode :extend))))
  (is (nil? (refused (assoc base :items (constantly ["x"]) :items-mode :replace))))
  (is (nil? (refused (assoc base :items-mode :extend))) ":extend without :items extends nothing")
  (doseq [mode [:replaces "replace" true nil :append]]
    (testing (pr-str mode)
      (is (str/includes? (str (refused (assoc base :items (constantly ["x"]) :items-mode mode)))
                         ":items-mode is :extend")))))

(deftest replacing-with-no-items-is-refused
  (is (str/includes? (str (refused (assoc base :items-mode :replace))) "the spec has no :items")))

(deftest items-mode-is-a-permitted-key
  (is (contains? change/canonical-keys :items-mode))
  (is (contains? change/permitted-keys :items-mode)))

(deftest compose-carries-items-mode
  (is (= :replace (:items-mode (change/compose base {:items (constantly ["x"]) :items-mode :replace})))))

;; --- the engine -----------------------------------------------------------------------

(defn- run
  "[result stderr launched changes] of spec run on shop through run-on!,
   babashka.process stubbed, flow/change! captured."
  [spec & {:keys [dry-run?]}]
  (let [launched (atom [])
        changes (atom [])
        err (java.io.StringWriter.)]
    (with-redefs [process/process (fn [& args] (swap! launched conj (vec args)) (throw (ex-info "stubbed" {})))
                  kubectl/current-context (constantly "ctx")
                  kubectl/current-cluster (constantly "cluster")
                  interact/confirm! (constantly true)
                  flow/change! (fn [config] (swap! changes conj config) true)]
      (let [result (binding [*err* err flow/*dry-run* (boolean dry-run?)]
                     (mutation/run-on! spec "shop" {} nil))]
        [result (text/strip-escapes (str err)) @launched @changes]))))

(defn- confirmed-items
  [spec]
  (let [[result _ launched [change]] (run spec)]
    (is (true? result))
    (is (empty? launched))
    (get-in change [:confirmation :items])))

(deftest a-change-with-no-items-confirms-the-objects-its-plan-deletes
  (is (= ["delete secrets shop/a" "delete secrets shop/b"] (confirmed-items base))))

(deftest a-selector-delete-adds-a-line-describing-the-call
  (let [spec (assoc base :effect (fn [{:keys [context]}]
                                   (effect/plan (effect/kubectl context "-n" "shop" "delete" "secrets" "a")
                                                (effect/kubectl context "-n" "shop" "delete" "secrets" "b")
                                                (effect/kubectl context "-n" "shop" "delete" "pods" "--selector=app=web"))))]
    (is (= ["delete secrets shop/a" "delete secrets shop/b" "kubectl -n shop delete pods --selector=app=web"]
           (confirmed-items spec)))))

(deftest declared-items-follow-the-derived-lines
  (is (= ["delete secrets shop/a" "delete secrets shop/b" "the Database survives, and the next step drops it"]
         (confirmed-items (assoc base :items (constantly ["the Database survives, and the next step drops it"]))))))

(deftest a-change-declaring-replacing-items-shows-exactly-those
  (is (= ["host: web.example.org" "secret keys: password"]
         (confirmed-items (assoc base :items (constantly ["host: web.example.org" "secret keys: password"])
                                 :items-mode :replace)))))

(deftest a-rehearsal-lists-the-derived-lines-too
  (let [[_ _ launched [change]] (run base :dry-run? true)]
    (is (empty? launched))
    (is (= ["delete secrets shop/a" "delete secrets shop/b"] (get-in change [:confirmation :items])))))

(deftest an-effect-type-acting-on-no-cluster-object-is-its-description
  (effect/register-effect-type! ::write-file
                                {:args ["path"]
                                 :describe (fn [[path]] (str "write " path))
                                 :touches (fn [_] [])
                                 :destructive? false
                                 :perform (fn [_] true)})
  (is (= ["write /etc/x.conf"] (touched/effect-lines [::write-file "/etc/x.conf"])))
  (is (= ["write /etc/x.conf" "shop"] (confirmed-items (assoc base :effect (fn [_] (effect/plan [::write-file "/etc/x.conf"])))))
      "the description, then the pick it does not name"))

(deftest a-plan-of-notes-only-confirms-the-pick
  (is (= ["shop"] (confirmed-items (assoc base :effect (fn [_] (effect/plan (effect/note "nothing to do"))))))))

(deftest an-effect-type-whose-touches-reads-is-refused-before-anything-starts
  (effect/register-effect-type! ::reading
                                {:args ["x"]
                                 :describe (fn [[x]] (str "reading " x))
                                 :touches (fn [_] (kubectl/get-namespaced "ctx" "shop" "secrets") [])
                                 :perform (fn [_] true)})
  (let [[result err launched changes] (run (assoc base :effect (fn [_] (effect/plan [::reading "x"]))))]
    (is (false? result))
    (is (str/includes? err "reached outside the process") err)
    (is (empty? launched))
    (is (empty? changes))))
