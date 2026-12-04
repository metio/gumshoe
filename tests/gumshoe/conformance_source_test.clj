;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns gumshoe.conformance-source-test
  "The source checks of gumshoe.conformance - context keys, the kube
   context, gumshoe call arities - against the fixture casebook under
   tests/fixtures/conformance_source and against inline sources. Each check
   is shown firing and shown silent, since a gate nobody has seen fail is
   not known to work."
  (:require [babashka.fs :as fs]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [gumshoe.conformance :as conformance]))

(def ^:private fixture "tests/fixtures/conformance_source")

(defn- fixture-files
  [side]
  (conformance/clj-files [(str fixture "/" side)]))

(defn- by-check
  [findings]
  (into {} (for [[check found] (group-by :check findings)]
             [check (set (map #(str (fs/file-name (:file %))) found))])))

(deftest the-fixture-casebook-names-each-mistake-in-its-own-file
  (let [found (conformance/source-problems (fixture-files "bad"))]
    (is (= {:context-key #{"context_key.clj"}
            :kube-context #{"kubeconfig.clj"}
            :arity #{"arity.clj"}}
           (by-check found))
        (str/join "\n" (map conformance/format-finding found)))
    (testing "and each finding says what is wrong"
      (let [message (fn [check] (:message (first (filter #(= check (:check %)) found))))]
        (is (str/includes? (message :context-key) ":verify"))
        (is (str/includes? (message :context-key) ":replicas"))
        (is (str/includes? (message :kube-context) "kubectl/current-context"))
        (is (str/includes? (message :arity) "kubectl/get-all with 1 argument"))))))

(deftest a-call-threaded-through-arrow-or-some-arrow-passes
  (let [files (fixture-files "good")]
    (is (= 2 (count files)))
    (doseq [file files]
      (is (empty? (conformance/source-problems [file])) file))))

(deftest report-notes-the-source-checks-until-each-is-required
  (let [{:keys [books libraries]} (conformance/files-in {:books [(str fixture "/bad/runbooks")]
                                                         :libraries [(str fixture "/bad/libraries")]})
        opts {:books books :libraries libraries :license "0BSD" :load? false}
        source? #(contains? #{:context-key :kube-context :arity} (:check %))
        checks (fn [findings] (set (map :check (filter source? findings))))
        noted (conformance/report opts)
        required (conformance/report (assoc opts :context-keys :require :kube-context :require
                                            :arities :require))
        one (conformance/report (assoc opts :arities :require))]
    (is (= #{} (checks (:findings noted))))
    (is (= #{:context-key :kube-context :arity} (checks (:advisories noted))))
    (is (= #{:context-key :kube-context :arity} (checks (:findings required))))
    (is (= #{} (checks (:advisories required))))
    (is (= #{:arity} (checks (:findings one))))
    (is (= #{:context-key :kube-context} (checks (:advisories one))))))

;; --- inline sources ----------------------------------------------------------

(defn- with-source
  "Calls f with the parsed file written from src."
  [src f]
  (let [dir (fs/create-temp-dir {:prefix "gumshoe-conformance-source"})
        file (str (fs/path dir "src.clj"))]
    (try
      (spit file src)
      (f [(conformance/parse file)])
      (finally (fs/delete-tree dir)))))

(defn- problems
  [check src]
  (with-source src (fn [parsed] (vec (check parsed)))))

(def ^:private kubectl-ns "(ns x \"x\" (:require [gumshoe.kubectl :as kubectl]))\n")

(deftest every-threading-flavour-hands-the-call-its-argument
  (doseq [[flavour body] {"->" "(-> c (kubectl/get-all \"pods\"))"
                          "->>" "(->> \"pods\" (kubectl/get-all c))"
                          "some->" "(some-> c (kubectl/get-all \"pods\") :items)"
                          "some->>" "(some->> \"pods\" (kubectl/get-all c) :items)"
                          "cond->" "(cond-> c p (kubectl/get-all \"pods\"))"
                          "cond->>" "(cond->> \"pods\" p (kubectl/get-all c))"
                          "as->" "(as-> c $ (kubectl/get-all $ \"pods\"))"
                          "doto" "(doto c (kubectl/get-all \"pods\"))"
                          "clojure.core/->" "(clojure.core/-> c (kubectl/get-all \"pods\"))"
                          "nested" "(-> c (some-> (kubectl/get-all \"pods\")) :items)"}]
    (testing flavour
      (is (empty? (problems conformance/arity-problems (str kubectl-ns body))))
      (is (empty? (problems conformance/kube-context-problems (str kubectl-ns body))))))
  (testing "a call wrong even through the thread is still named"
    (is (= [:arity] (map :check (problems conformance/arity-problems
                                          (str kubectl-ns "(-> c (kubectl/get-all \"pods\" \"x\"))")))))))

(deftest the-arity-check-reads-the-loaded-arglists
  (testing "a variadic arity takes any count from its fixed parameters"
    (is (empty? (problems conformance/arity-problems
                          (str kubectl-ns "(kubectl/get-json c \"pods\" \"-l\" \"a=b\")"))))
    (is (= 1 (count (problems conformance/arity-problems (str kubectl-ns "(kubectl/get-json)"))))))
  (testing "a fully qualified call is judged without an alias"
    (is (= 1 (count (problems conformance/arity-problems "(ns x \"x\") (gumshoe.kubectl/get-all c)")))))
  (testing "a casebook namespace is not judged"
    (is (empty? (problems conformance/arity-problems
                          "(ns x \"x\" (:require [casebook.kubectl :as kubectl])) (kubectl/get-all c)"))))
  (testing "a quoted form or a comment block is data"
    (is (empty? (problems conformance/arity-problems
                          (str kubectl-ns "(def f '(kubectl/get-all c)) (comment (kubectl/get-all c))")))))
  (is (conformance/accepts? '([a b] [a b & more]) 5))
  (is (not (conformance/accepts? '([a b]) 1))))

(deftest the-kube-context-check-names-every-way-around-the-run
  (let [found (fn [src] (mapv :message (problems conformance/kube-context-problems (str kubectl-ns src))))]
    (is (= 1 (count (found "(kubectl/current-cluster)"))))
    (is (str/includes? (first (found "(kubectl/get-json \"prod\" \"pods\")")) "the literal context \"prod\""))
    (is (= 1 (count (found "(kubectl/get-all nil \"pods\")"))))
    (is (str/includes? (first (found "(shell/execute \"kubectl\" \"get\" \"pods\")")) "without --context"))
    (is (= 1 (count (found "(apply shell/execute (concat [\"kubectl\"] [\"get\" \"pods\"]))")))))
  (testing "and is silent on a call that hands kubectl the run's context"
    (doseq [src ["(kubectl/get-all context \"pods\")"
                 "(kubectl/get-all (:context ctx) \"pods\")"
                 "(shell/execute \"kubectl\" (str \"--context=\" ctx) \"get\" \"pods\")"
                 "(apply run \"kubectl\" (plugin-args context \"netshoot\"))"
                 "(shell/execute \"kubectl\" \"config\" \"view\")"
                 "(= \"kubectl\" (first argv))"
                 "(gumshoe.kube-context/current-context)"
                 "(def readers '#{kubectl/current-context})"]]
      (is (empty? (problems conformance/kube-context-problems (str kubectl-ns src))) src))))

(deftest the-context-key-check-judges-a-spec-against-what-it-declares
  (let [judged (fn [spec] (conformance/spec-context-keys {} spec))]
    (is (= [[:verify :replicas]]
           (judged '{:derive (fn [{:keys [target]}] {:pods [target]})
                     :verify (fn [{:keys [pods replicas]}] [pods replicas])})))
    (testing "the keys the engine binds, :values and :reads names, and assoc keys count as declared"
      (is (empty? (judged '{:values {:at (fn [_] 1)}
                            :reads {:pod (fn [_] 2)}
                            :effect (fn [{:keys [context cluster target opts ref object refs objects at pod]}] nil)})))
      (is (empty? (judged '{:derive (fn [ctx] (assoc ctx :n 1))
                            :refusal (fn [{:keys [n]}] n)}))))
    (testing "a {local :key} binding is read too"
      (is (= [[:effect :missing]]
             (judged '{:derive (fn [_] {:a 1}) :effect (fn [{a :a m :missing}] [a m])}))))
    (testing "a key a helper builds counts when the helper is indexed"
      (is (empty? (conformance/spec-context-keys
                   {"helper" #{:drift}}
                   '{:derive (fn [ctx] (merge {:a 1} (h/helper ctx)))
                     :verify (fn [{:keys [a drift]}] [a drift])}))))
    (testing "what a spec declares is unknown, so it is not judged"
      (is (nil? (judged '{:derive (fn [ctx] (h/derived ctx)) :verify (fn [{:keys [x]}] x)})))
      (is (nil? (judged '{:derive derive-fn :verify (fn [{:keys [x]}] x)})))
      (is (nil? (judged '{:values shared-values :verify (fn [{:keys [x]}] x)}))))))

(deftest gumshoe-names-the-helpers-of-a-file-by-bare-name
  (is (= {"derived" #{:drift :read}}
         (with-source "(ns h \"h\") (defn derived [ctx] {:drift 1 :read 2})"
           conformance/defined-keys))))
