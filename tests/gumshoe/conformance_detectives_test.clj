;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns gumshoe.conformance-detectives-test
  "The detective rules of gumshoe.conformance: a detective must declare an
   evidence key detective/unread? reads, and the keys it declares must be
   ones its book's evidence holds."
  (:require [babashka.fs :as fs]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [gumshoe.conformance :as conformance]
            [gumshoe.detective :as detective]
            [gumshoe.detectives.registry :as registry]))

(def ^:private none (fn [_] []))

(defn- no-key-problem?
  [problems]
  (boolean (some #(str/starts-with? % "declares no evidence key") problems)))

;; --- detective-problems: pure over the detective map --------------------------

(deftest a-detective-declaring-no-evidence-key-is-a-problem
  (doseq [d [{:name "bare" :detect none}
             {:name "empty" :requires [] :joins [] :consults [] :judges [] :detect none}
             {:name "nils" :requires nil :joins nil :consults nil :judges nil :detect none}
             {:name "lists" :requires () :judges #{} :detect none}]]
    (testing (:name d)
      (is (= 1 (count (conformance/detective-problems d))))
      (is (no-key-problem? (conformance/detective-problems d))))))

(deftest each-evidence-key-kind-alone-is-enough
  (doseq [kind conformance/evidence-key-kinds]
    (testing kind
      (is (empty? (conformance/detective-problems {:name "one" kind ["pods"] :detect none}))))))

(deftest an-evidence-key-kind-that-is-not-a-list-is-a-problem
  (testing "a string is read as its characters, so it is no declaration"
    (let [problems (conformance/detective-problems {:name "s" :requires "pods" :detect none})]
      (is (some #(str/includes? % "declares :requires as \"pods\", which is not a list of evidence keys") problems))
      (is (no-key-problem? problems) "and it declares no key besides")))
  (testing "a map is not a list of keys either"
    (is (some #(str/starts-with? % "declares :judges as {")
              (conformance/detective-problems {:name "m" :requires ["pods"] :judges {"pods" true} :detect none}))))
  (testing "a malformed kind beside a good one is the one problem"
    (is (= 1 (count (conformance/detective-problems {:name "k" :requires ["pods"] :joins :pods :detect none}))))))

(def ^:private gen-keys
  (gen/one-of [(gen/return nil) (gen/return [])
               (gen/vector (gen/elements ["pods" "services" "hosts" :now]) 1 3)]))

(def ^:private gen-detective
  (gen/fmap (fn [[r j c u]] (cond-> {:name "generated" :detect none}
                              (some? r) (assoc :requires r)
                              (some? j) (assoc :joins j)
                              (some? c) (assoc :consults c)
                              (some? u) (assoc :judges u)))
            (gen/tuple gen-keys gen-keys gen-keys gen-keys)))

(deftest the-no-key-problem-is-exactly-a-detective-unread-never-marks
  (testing "over evidence nobody filled, unread? marks every detective that declares a key, and none that declares none"
    (let [result (tc/quick-check 300 (prop/for-all [d gen-detective]
                                                    (= (no-key-problem? (conformance/detective-problems d))
                                                       (not (detective/unread? d {}))))
                                 :seed 20261204)]
      (is (:pass? result) (pr-str (:shrunk result))))))

(deftest detectives-in-finds-a-detective-and-a-set-of-them
  (let [d {:name "d" :requires ["pods"] :detect none}]
    (is (= [d] (conformance/detectives-in d)))
    (is (= [d d] (conformance/detectives-in [d d])))
    (is (= [d] (conformance/detectives-in (list d))))
    (is (nil? (conformance/detectives-in [])))
    (is (nil? (conformance/detectives-in [d {:name "no detect"}])) "a mixed vector is no set of detectives")
    (is (nil? (conformance/detectives-in {:name "x" :detect "not a function"})))
    (is (nil? (conformance/detectives-in {:detect none})) "a detective has a name")
    (is (nil? (conformance/detectives-in "pods")))
    (is (= [{:name "v" :detect #'none}] (conformance/detectives-in {:name "v" :detect #'none})) "a var is callable")))

(deftest declared-keys-are-each-key-once-in-unread-order
  (is (= ["a" "b" "c" "d"]
         (conformance/declared-keys {:judges ["d" "a"] :consults ["c"] :joins ["b" "a"] :requires ["a"]})))
  (is (= [] (conformance/declared-keys {:requires "pods" :judges {"x" 1}}))))

;; --- evidence keys against what a book's evidence holds -----------------------

(deftest unprovided-keys-names-each-declared-key-the-evidence-lacks
  (let [d {:name "pooler" :requires ["poolers"] :joins ["poolers" "services" "endpointslices"] :judges ["poolers"]}]
    (is (= [] (conformance/unprovided-keys d #{"poolers" "services" "endpointslices"})))
    (is (= [{:key "services" :kind :joins} {:key "endpointslices" :kind :joins}]
           (conformance/unprovided-keys d #{"poolers"})))
    (is (= [{:key "poolers" :kind :requires} {:key "poolers" :kind :joins} {:key "services" :kind :joins}
            {:key "endpointslices" :kind :joins} {:key "poolers" :kind :judges}]
           (conformance/unprovided-keys d #{}))
        "a key under two kinds is named under each")))

(deftest undeclared-reads-are-evidence-keys-no-detective-declares
  (let [ds [{:name "a" :requires ["hosts"]} {:name "b" :consults ["records"]}]
        evidence {:now :t "cluster" "c" "config" {} "options" {} "hosts" [] "records" [] "zones" nil "scope" ["h"]}]
    (is (= ["scope" "zones"] (conformance/undeclared-reads ds evidence))
        "the harness keys are no reads")
    (is (= ["zones"] (conformance/undeclared-reads ds evidence #{"scope"}))
        "a key the collection fills from the options is left out when named")
    (is (= [] (conformance/undeclared-reads ds (select-keys evidence [:now "hosts" "records"]))))))

(deftest evidence-key-problems-joins-both-directions
  (let [ds [{:name "dns-a" :requires ["hosts"] :joins ["hosts" "loadBalancers"]}
            {:name "dns-b" :judges ["hosts"]}]]
    (is (= {:declared-unprovided [] :undeclared []}
           (conformance/evidence-key-problems ds {"hosts" [] "loadBalancers" nil})))
    (is (= {:declared-unprovided [{:detective "dns-a" :key "loadBalancers" :kind :joins}]
            :undeclared ["zones"]}
           (conformance/evidence-key-problems ds {"hosts" [] "zones" []})))
    (is (= {:declared-unprovided [] :undeclared []}
           (conformance/evidence-key-problems [{:name "t" :requires ["x"]}] {"x" [] "threshold" 3}
                                              {:not-reads #{"threshold"}})))
    (testing "a harness key is always provided"
      (is (= [] (:declared-unprovided (conformance/evidence-key-problems [{:name "clock" :consults [:now]}] {})))))))

(deftest a-book-without-collect-reads-only-the-required-keys
  (is (= (into conformance/harness-evidence-keys ["pods" "services"])
         (conformance/read-keys [{:name "a" :requires ["pods"] :joins ["endpointslices"]}
                                 {:name "b" :requires ["services"] :judges ["pods"]}
                                 {:name "c" :requires "malformed"}]))))

;; --- the gate, over a casebook it does not know -------------------------------

(def ^:private header
  (str ";; SPDX-FileCopyrightText: The casebook Authors\n"
       ";; SPDX-License-" "Identifier: Apache-2.0\n\n"))

(def ^:private detective-library
  (str header
       "(ns casebook.detectives.audit\n"
       "  \"Two sets of checks: one sound, one holding a check that declares nothing.\")\n\n"
       "(def sound\n"
       "  [{:name \"ownership\" :requires [\"objects\"] :judges [\"objects\"] :detect (fn [_] [])}])\n\n"
       "(def leaky\n"
       "  [{:name \"silent\" :detect (fn [_] [])}\n"
       "   {:name \"loud\" :requires [\"objects\"] :detect (fn [_] [])}])\n\n"
       "(defn built [owners]\n"
       "  [{:name \"built\" :detect (fn [_] owners)}])\n"))

(def ^:private listing-book
  (str header
       "(ns casebook.audit.listed\n"
       "  \"Lists the library's checks.\"\n"
       "  (:require [casebook.detectives.audit :as audit]\n"
       "            [gumshoe.detective :as detective]))\n\n"
       "(detective/book\n"
       " {:description \"Lists\"\n"
       "  :detectives (into audit/sound audit/leaky)})\n"))

(def ^:private building-book
  (str header
       "(ns casebook.audit.built\n"
       "  \"Builds its check with a library function, as it runs.\"\n"
       "  (:require [casebook.detectives.audit :as audit]\n"
       "            [gumshoe.detective :as detective]))\n\n"
       "(detective/book\n"
       " {:description \"Builds\"\n"
       "  :detectives (audit/built [\"fahrplan\"])\n"
       "  :collect (fn [_] {})})\n"))

(def ^:private joining-book
  (str header
       "(ns casebook.audit.joining\n"
       "  \"Joins and consults keys nothing reads, without a collection; reads what another check requires.\"\n"
       "  (:require [gumshoe.detective :as detective]))\n\n"
       "(detective/book\n"
       " {:description \"Joins\"\n"
       "  :detectives [{:name \"pooler\" :requires [\"poolers\"] :joins [\"poolers\" \"services\"] :detect (fn [_] [])}\n"
       "               {:name \"lb\" :requires [\"ingresses\"] :consults [\"endpointslices\"] :detect (fn [_] [])}]})\n"))

(def ^:private sharing-book
  (str header
       "(ns casebook.audit.sharing\n"
       "  \"Joins a key another of its checks requires, so the book reads it.\"\n"
       "  (:require [gumshoe.detective :as detective]))\n\n"
       "(detective/book\n"
       " {:description \"Shares\"\n"
       "  :detectives [{:name \"pooler\" :requires [\"poolers\"] :joins [\"poolers\" \"services\"] :detect (fn [_] [])}\n"
       "               {:name \"lb\" :requires [\"services\"] :detect (fn [_] [])}]})\n"))

(def ^:private collecting-book
  (str header
       "(ns casebook.audit.collecting\n"
       "  \"Joins keys its own collection fills.\"\n"
       "  (:require [gumshoe.detective :as detective]))\n\n"
       "(detective/book\n"
       " {:description \"Collects\"\n"
       "  :detectives [{:name \"dns\" :requires [\"hosts\"] :joins [\"hosts\" \"loadBalancers\"] :detect (fn [_] [])}]\n"
       "  :collect (fn [_] {\"hosts\" [] \"loadBalancers\" []})})\n"))

(defn- casebook!
  "A casebook in a temporary directory: {relative path -> content}."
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
   :libraries [(str (fs/path root "libraries"))]})

(defn- detective-findings
  [findings]
  (vec (sort-by (juxt :file :message) (filter #(= :detective (:check %)) findings))))

(deftest every-detective-a-casebook-defines-is-judged-once
  (let [root (casebook! {"libraries/casebook/detectives/audit.clj" detective-library
                         "runbooks/audit/listed.clj" listing-book
                         "runbooks/audit/built.clj" building-book
                         "runbooks/audit/joining.clj" joining-book
                         "runbooks/audit/sharing.clj" sharing-book
                         "runbooks/audit/collecting.clj" collecting-book})]
    (try
      (let [findings (detective-findings (conformance/findings-in (roots root)))
            by-name (group-by #(str (fs/file-name (:file %))) findings)]
        (is (= #{"audit.clj" "built.clj" "joining.clj"} (set (keys by-name)))
            "the listing, sharing and collecting books are clean")
        (testing "a library's check is named once, against the library, though a book lists it"
          (is (= 1 (count (get by-name "audit.clj"))))
          (is (str/starts-with? (:message (first (get by-name "audit.clj")))
                                "detective casebook.detectives.audit/leaky \"silent\" declares no evidence key")))
        (testing "a check a book builds as it loads is judged against the book"
          (is (= 1 (count (get by-name "built.clj"))))
          (is (str/starts-with? (:message (first (get by-name "built.clj"))) "detective \"built\" declares no evidence key")))
        (testing "a key a book without :collect never reads is named per detective and key"
          (is (= ["detective \"lb\" declares \"endpointslices\" under :consults, which this book never reads"
                  "detective \"pooler\" declares \"services\" under :joins, which this book never reads"]
                 (sort (map #(first (str/split (:message %) #":(?= without)")) (get by-name "joining.clj")))))
          (is (every? #(str/includes? (:message %) "unread on every run") (get by-name "joining.clj")))))
      (testing ":detectives :advise turns the findings into notes"
        (let [{:keys [findings advisories]} (conformance/report-in (assoc (roots root) :detectives :advise))]
          (is (= [] (detective-findings findings)))
          (is (= 4 (count (detective-findings advisories))))))
      (testing "verify! fails naming the detective"
        (let [err (java.io.StringWriter.)
              e (binding [*out* (java.io.StringWriter.) *err* err]
                  (try (conformance/verify! (roots root)) nil
                       (catch clojure.lang.ExceptionInfo e e)))]
          (is (= 1 (:babashka/exit (ex-data e))))
          (is (str/includes? (str err) "\"silent\" declares no evidence key"))
          (is (str/includes? (str err) "(detective)"))))
      (finally (fs/delete-tree root)))))

(deftest a-scope-is-resolved-as-the-book-resolves-it
  (let [root (casebook! {"runbooks/scoped.clj"
                         (str header
                              "(ns casebook.audit.scoped\n"
                              "  \"Runs a scope.\"\n"
                              "  (:require [gumshoe.detective :as detective]))\n\n"
                              "(detective/book {:description \"Scoped\" :scope :conformance-detectives-test})\n")})
        for-scope registry/for-scope]
    (try
      ;; stubbed rather than registered: the registry is process-wide, and a
      ;; check registered here would join every later :all scan
      (with-redefs [registry/for-scope (fn [scope]
                                         (if (= :conformance-detectives-test scope)
                                           [{:name "scoped-silent" :detect (fn [_] [])}]
                                           (for-scope scope)))]
        (let [findings (detective-findings (conformance/findings-in (roots root)))]
          (is (= 1 (count findings)))
          (is (str/ends-with? (:file (first findings)) "runbooks/scoped.clj"))
          (is (str/starts-with? (:message (first findings)) "detective \"scoped-silent\" declares no evidence key"))))
      (finally (fs/delete-tree root)))))
