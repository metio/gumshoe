;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns gumshoe.change-keys-test
  "normalize refuses a change key that is neither canonical, an alias nor a
   key a playbook's change step carries, so a misspelt hook fails the spec
   instead of being carried inert while the change runs without it."
  (:require [babashka.fs :as fs]
            [clojure.set :as set]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [gumshoe.change :as change]
            [gumshoe.conformance :as conformance]))

(def ^:private base
  {:title "cordon"
   :select {:mode :one :label "Node" :candidates (fn [_] [])}
   :confirm {:action "cordon a node"}
   :effect (fn [_] [])
   :verify (fn [_] [])})

(defn- refusal
  "The ex-info normalize throws for spec, or nil when it accepts it."
  [spec]
  (try (change/normalize spec) nil
       (catch clojure.lang.ExceptionInfo e
         (when (change/invalid? e) e))))

(deftest a-misspelt-hook-beside-the-real-one-is-refused-by-name
  (let [e (refusal (assoc base :verifyy (fn [_] [])))]
    (is (some? e))
    (is (= [:verifyy] (:unknown-keys (ex-data e))))
    (is (str/includes? (ex-message e) ":verifyy (did you mean :verify?)") (ex-message e))
    (is (str/includes? (ex-message e) "neither a key of a change nor an alias of one"))
    (testing "the message lists every key a change may carry"
      (doseq [k change/permitted-keys]
        (is (str/includes? (ex-message e) (str k)) (str k))))))

(deftest every-common-misspelling-is-refused
  (doseq [[k meant] [[:preconditionn :precondition] [:refusals :refusal] [:item :items]
                     [:verif :verify] [:recheks :recheck] [:prerequisite :prerequisites]
                     [:confirmation :confirm]]]
    (testing (str k)
      (let [e (refusal (assoc base k (fn [_] nil)))]
        (is (some? e) (str k " was carried"))
        (is (= [k] (:unknown-keys (ex-data e))))
        (when (not= :confirmation k)
          (is (str/includes? (ex-message e) (str "(did you mean " meant "?)")) (ex-message e)))))))

(deftest a-key-far-from-every-permitted-key-gets-no-suggestion
  (let [e (refusal (assoc base :frobnicate true))]
    (is (= [:frobnicate] (:unknown-keys (ex-data e))))
    (is (not (str/includes? (ex-message e) "did you mean")) (ex-message e))))

(deftest several-unknown-keys-are-all-named
  (let [e (refusal (assoc base :verifyy 1 :itemz 2 :zzz 3))]
    (is (= [:itemz :verifyy :zzz] (:unknown-keys (ex-data e))))
    (is (str/includes? (ex-message e) "which are neither"))))

(deftest string-and-symbol-keys-are-refused
  (doseq [k ["verify" 'verify 1]]
    (testing (pr-str k)
      (is (= [k] (:unknown-keys (ex-data (refusal (assoc base k (fn [_] [])))))))
      (is (nil? (#'change/closest-key k)) "only a keyword gets a suggestion"))))

(deftest qualified-keys-are-carried
  (let [spec (assoc base ::bookkeeping 1 :gumshoe.playbook/derived {:a 1})
        canonical (change/normalize spec)]
    (is (= 1 (::bookkeeping canonical)))
    (is (= {:a 1} (:gumshoe.playbook/derived canonical)))))

(deftest the-keys-a-playbook-change-step-carries-are-permitted
  (let [canonical (change/normalize (assoc base :outline ["acts on the node"] :outline-now (fn [_] [])))]
    (is (= ["acts on the node"] (:outline canonical)))
    (is (fn? (:outline-now canonical)))))

(deftest every-canonical-key-is-permitted
  (let [canonical (change/normalize (assoc base
                                           :description "d" :options {} :prerequisites {}
                                           :touches {:patch [] :delete []}
                                           :reads {:a (fn [_] 1)} :values {:b (fn [_] 2)}
                                           :refusal (fn [_] nil) :items (fn [_] [])
                                           :announce (fn [_] "m") :done (fn [_] false)
                                           :recovery "r" :confirmed? true :no-guard "why"))]
    (is (empty? (change/unknown-keys canonical)))))

(def ^:private alias-specs
  "One spec per documented alias, each accepted on its own."
  {:subject (assoc base :subject {:type "nodes"})
   :subjects-fn (assoc base :subjects (fn [_] []))
   :pin (assoc base :pin (fn [_] nil))
   :precondition (assoc base :precondition (fn [_] true))
   :problems (assoc base :problems (fn [_] []))
   :empty-message (assoc base :empty-message "every node is cordoned")
   :announce? (assoc base :announce? false)
   :satisfied? (assoc base :satisfied? true)
   :derive (assoc base :derive (fn [_] {}))
   :recheck (assoc base :recheck (fn [_] {}) :precondition (fn [_] true))
   :all-at-once (assoc base :subject {:type "nodes"} :precondition (fn [_] true)
                       :empty-message "none" :announce? false :satisfied? true
                       :derive (fn [_] {}) :recheck (fn [_] {}))})

(deftest a-spec-using-every-documented-alias-still-normalizes
  (doseq [[label spec] alias-specs]
    (testing label
      (is (nil? (refusal spec)) (some-> (refusal spec) ex-message))
      (let [canonical (change/normalize spec)]
        (is (empty? (set/intersection change/alias-keys (set (keys canonical))))
            "normalize leaves no alias behind")
        (is (empty? (change/unknown-keys canonical)))
        (is (= canonical (change/normalize canonical)) "idempotent")))))

(deftest every-alias-in-the-namespace-doc-is-an-alias-key
  (let [doc (:doc (meta (find-ns 'gumshoe.change)))
        documented (->> (re-seq #"(?m)^\s{5}(:[a-z?-]+) " (subs doc (str/index-of doc "Aliases, accepted indefinitely")))
                        (map (comp keyword #(subs % 1) second))
                        set)]
    (is (= change/alias-keys (set/intersection documented change/alias-keys)))
    (is (contains? documented :subject) "positive control: the scan reads the alias list")))

(deftest the-permitted-keys-are-the-union
  (is (= change/permitted-keys (set/union change/canonical-keys change/alias-keys change/step-keys)))
  (is (empty? (set/intersection change/canonical-keys change/alias-keys)) "an alias is never canonical")
  (is (contains? change/permitted-keys :verify))
  (is (not (contains? change/permitted-keys :verifyy))))

(deftest compose-refuses-a-part-carrying-an-unknown-key
  (let [e (try (change/compose base {:verifyy (fn [_] [])}) nil
               (catch clojure.lang.ExceptionInfo e e))]
    (is (some? e))
    (is (change/invalid? e))
    (is (= [:verifyy] (:unknown-keys (ex-data e))))))

(deftest conformance-reports-the-unknown-key-as-the-spec-problem
  (is (= 1 (count (conformance/spec-problems {:spec (assoc base :verifyy (fn [_] [])) :select nil}))))
  (is (str/starts-with? (first (conformance/spec-problems {:spec (assoc base :verifyy (fn [_] [])) :select nil}))
                        "is refused: the spec carries :verifyy (did you mean :verify?)")))

;; --- a casebook's gate ---------------------------------------------------------------

(def ^:private header
  (str ";; SPDX-FileCopyrightText: The casebook Authors\n"
       ";; SPDX-License-" "Identifier: Apache-2.0\n\n"))

(defn- book
  [ns spec]
  (str header
       "(ns " ns "\n"
       "  \"Cordons a node.\"\n"
       "  (:require [gumshoe.mutation :as mutation]))\n\n"
       "(mutation/book " spec ")\n"))

(defn- library
  [ns spec]
  (str header
       "(ns " ns "\n"
       "  \"A shared cordon step.\")\n\n"
       "(def cordon " spec ")\n"))

(def ^:private typo-spec
  (str "{:description \"Cordons a node\" :select {:mode :one :label \"Node\" :candidates (fn [_] [])}"
       " :confirm {:action \"cordon a node\" :destructive? false} :prerequisites {:installed-tools [\"kubectl\"]} :effect (fn [_] [])"
       " :verify (fn [_] []) :verifyy (fn [_] []) :recovery \"uncordon it\"}"))

(def ^:private clean-spec
  (str/replace typo-spec " :verifyy (fn [_] [])" ""))

(defn- casebook!
  [files]
  (let [root (fs/create-temp-dir {:prefix "casebook"})]
    (doseq [[path content] files
            :let [file (fs/path root path)]]
      (fs/create-dirs (fs/parent file))
      (spit (str file) content))
    (str root)))

(defn- roots
  [root]
  {:books [(str (fs/path root "runbooks"))]
   :libraries [(str (fs/path root "libraries"))]
   :license false})

(defn- verify-output
  [opts]
  (let [err (java.io.StringWriter.)
        result (try (binding [*out* (java.io.StringWriter.) *err* err]
                      {:checked (conformance/verify! opts)})
                    (catch clojure.lang.ExceptionInfo e {:thrown e}))]
    (assoc result :err (str err))))

(deftest a-casebook-book-with-a-misspelt-key-fails-its-gate-naming-the-file-and-the-key
  (let [root (casebook! {"runbooks/cordon.clj" (book "casebook.keys.cordon" typo-spec)})]
    (try
      (let [{:keys [thrown err]} (verify-output (roots root))]
        (is (some? thrown) err)
        (is (= 1 (:babashka/exit (ex-data thrown))))
        (is (re-find #"cordon\.clj: .*:verifyy \(did you mean :verify\?\)" err) err))
      (finally (fs/delete-tree root)))))

(deftest a-casebook-library-spec-with-a-misspelt-key-fails-its-gate-naming-the-file-and-the-key
  (let [root (casebook! {"libraries/casebook/keys/steps.clj" (library "casebook.keys.steps" typo-spec)
                         "runbooks/.keep" ""})]
    (try
      (let [{:keys [thrown err]} (verify-output (roots root))]
        (is (some? thrown) err)
        (is (re-find #"steps\.clj: mutation spec casebook\.keys\.steps/cordon is refused: the spec carries :verifyy" err) err))
      (finally (fs/delete-tree root)))))

(deftest the-same-casebook-without-the-typo-passes-its-gate
  (let [root (casebook! {"runbooks/cordon.clj" (book "casebook.keys.clean" clean-spec)
                         "libraries/casebook/keys/clean_steps.clj" (library "casebook.keys.clean-steps" clean-spec)})]
    (try
      (let [{:keys [thrown checked err]} (verify-output (roots root))]
        (is (nil? thrown) err)
        (is (= 2 checked) err))
      (finally (fs/delete-tree root)))))
