;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns gumshoe.dsl-effect-test
  "gumshoe.dsl's [:effect <registered type> arg ..]: what compile refuses,
   what the registration contract of gumshoe.effect/register-effect-type!
   adds, and whole runs through gumshoe.mutation/run-on! of an effect that
   writes a file into a temporary directory, on the picked object and on
   each object of a read, against a fake cluster."
  (:require [briko.text :as text]
            [babashka.fs :as fs]
            [cheshire.core :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [gumshoe.announce :as announce]
            [gumshoe.change :as change]
            [gumshoe.conformance :as conformance]
            [gumshoe.dsl :as dsl]
            [gumshoe.dsl.registry :as registry]
            [gumshoe.effect :as effect]
            [gumshoe.flow :as flow]
            [gumshoe.interact :as interact]
            [gumshoe.kube-context :as kube-context]
            [gumshoe.mutation :as mutation]
            [gumshoe.offline :as offline]
            [gumshoe.outcome :as outcome]
            [gumshoe.reads]
            [gumshoe.shell :as shell]
            [gumshoe.testing.commands :as commands]
            [gumshoe.testing.plan :as plan]
            [gumshoe.verify :as verify]))

;; --- the registered effect types -----------------------------------------------------
;;
;; Other tests reset gumshoe.effect's registry wholesale, so every test that
;; needs these types registers them itself and restores the registry after.

(defn- file-says?
  "Whether file in dir exists and holds exactly text."
  [dir file text]
  (let [f (fs/file dir file)]
    (and (fs/exists? f) (= text (slurp f)))))

(def ^:private types
  {:dsl-effect-test/write-file
   {:describe (fn [[dir file _]] (str "write " file " in " dir))
    :perform (fn [[dir file text]] (spit (fs/file dir file) text) true)
    :args ["dir" "file" "text"]
    :destructive? false
    :touches (fn [_] [])
    :doc "writes a file"}

   :dsl-effect-test/remove-file
   {:describe (fn [[dir file]] (str "remove " file " from " dir))
    :perform (fn [[dir file]] (fs/delete-if-exists (fs/file dir file)) true)
    :args ["dir" "file"]
    :touches (fn [_] [])}

   :dsl-effect-test/label-file
   {:describe (fn [[dir namespace name]] (str "record " namespace "/" name " in " dir))
    :perform (fn [[dir namespace name]] (spit (fs/file dir (str namespace "-" name)) "seen") true)
    :args ["dir" "namespace" "name"]
    :destructive? false
    :touches (fn [[_ namespace name]] [{:type "configmaps" :namespace namespace :name name}])}

   :dsl-effect-test/sneaky
   {:describe (fn [_] "record something")
    :perform (fn [_] true)
    :args ["namespace" "name"]
    :destructive? false
    :touches (fn [[namespace name]] [{:type "configmaps" :namespace namespace :name name}])}

   :dsl-effect-test/untouched
   {:describe (fn [[file]] (str "write " file))
    :perform (fn [_] true)
    :args ["file"]
    :destructive? false}

   :dsl-effect-test/countless
   {:describe (fn [_] "something") :perform (fn [_] true) :destructive? false}

   :dsl-effect-test/reading-describe
   {:describe (fn [[file]] (str "write " file " for " (:out (shell/execute "git" "config" "user.name"))))
    :perform (fn [_] true)
    :args ["file"]
    :destructive? false}})

(defn- with-types
  "Calls thunk with the test effect types registered, and restores the effect
   type registry afterwards."
  [thunk]
  (let [saved @@#'effect/effect-types]
    (try
      (doseq [[op handlers] types] (effect/register-effect-type! op handlers))
      (thunk)
      (finally (reset! @#'effect/effect-types saved)))))

(registry/register! :gumshoe.dsl-effect-test/namespaces
                    {:fn (fn [_context] ["shop"]) :kind :candidates :args ["context"]
                     :doc "the namespaces a test offers"})

(registry/register! :gumshoe.dsl-effect-test/deployments
                    {:fn (fn [_context] ["shop/moodle"]) :kind :candidates :args ["context"]
                     :doc "the Deployments a test offers"})

(registry/register! :gumshoe.dsl-effect-test/file-says?
                    {:fn file-says? :kind :predicate :args ["dir" "file" "text"]
                     :doc "whether a file in a test directory holds the text"})

(registry/register! :gumshoe.dsl-effect-test/git-user
                    {:fn (fn [] (:out (shell/execute "git" "config" "user.name")))
                     :kind :value :args []
                     :doc "a :value function that reads, which a plan must refuse"})

(registry/register! :gumshoe.dsl-effect-test/configmaps
                    {:fn (fn [context namespace] (gumshoe.reads/listing context {:type "configmaps" :namespace namespace}))
                     :kind :read :args ["context" "namespace"]
                     :doc "a test read"})

;; --- the changes ---------------------------------------------------------------------

(defn- write
  "Writes shop.txt into dir, proven by reading the file back."
  [dir]
  {:gumshoe/dsl :v0-experimental
   :description "Writes the namespace's file"
   :target {:pick :one :label "namespace" :type "namespaces" :flag :namespace
            :candidates [:call :gumshoe.dsl-effect-test/namespaces [:context]]}
   :prerequisites {}
   :values {:dir dir}
   :state {:holds [:call :gumshoe.dsl-effect-test/file-says? [:value :dir] "shop.txt" "hello shop"]
           :says "shop.txt says hello"}
   :confirm {:action "write the namespace's file"}
   :announce false
   :effect [[:effect :dsl-effect-test/write-file [:value :dir] "shop.txt" "hello shop"]]})

(defn- write-each
  "Writes one file per ConfigMap of the namespace, holding its data.text."
  [dir]
  {:gumshoe/dsl :v0-experimental
   :description "Writes a file per ConfigMap"
   :target {:pick :one :label "namespace" :type "namespaces" :flag :namespace
            :candidates [:call :gumshoe.dsl-effect-test/namespaces [:context]]}
   :prerequisites {}
   :values {:dir dir}
   :reads {:maps [:list "configmaps" {:namespace [:target]}]}
   :confirm {:action "write a file per ConfigMap"}
   :announce false
   :effect [[:each :maps
             {:state {:holds [:call :gumshoe.dsl-effect-test/file-says? [:value :dir] [:each :metadata :name] [:each :data :text]]
                      :says "{each.metadata.name} is written"}}
             [:effect :dsl-effect-test/write-file [:value :dir] [:each :metadata :name] [:each :data :text]]]]})

(defn- remove-file
  "The write change turned into one that removes the namespace's file, its
   post-check holding once the file is gone."
  [dir]
  (-> (write dir)
      (assoc :description "Removes the namespace's file"
             :confirm {:action "remove the namespace's file"}
             :state {:holds [:not [:call :gumshoe.dsl-effect-test/file-says? [:value :dir] "shop.txt" "hello shop"]]
                     :says "shop.txt is gone"}
             :recovery "write shop.txt again"
             :effect [[:effect :dsl-effect-test/remove-file [:value :dir] "shop.txt"]])))

;; --- the fake cluster ----------------------------------------------------------------

(defn- object
  "A Kubernetes object of type named name, in namespace unless that is nil,
   with a uid and resource version; extra is merged over it."
  [type namespace name & {:as extra}]
  (merge {:kind type
          :metadata (cond-> {:name name :uid (str "uid-" name) :resourceVersion "1"}
                      namespace (assoc :namespace namespace))}
         extra))

(defn- cluster
  "A simulated cluster keyed by [type namespace name] holding the namespace
   shop and the objects extra."
  [& extra]
  (into {}
        (map (fn [o] [[(:kind o) (get-in o [:metadata :namespace]) (get-in o [:metadata :name])] o]))
        (cons (object "namespaces" nil "shop") extra)))

(defn- parse-argv
  "Splits a kubectl argv after its program into {:flags {name value-or-true}
   :words [..]}."
  [argv]
  (reduce (fn [acc arg]
            (if-let [[_ k v] (re-matches #"--([^=]+)(?:=(.*))?" arg)]
              (assoc-in acc [:flags k] (or v true))
              (update acc :words conj arg)))
          {:flags {} :words []}
          (rest argv)))

(defn- respond
  "The process result of a kubectl call against objects: gets answer from
   them, a missing object is NotFound, and an exec succeeds."
  [objects argv]
  (let [{:keys [flags words]} (parse-argv argv)
        [verb type name] words
        ns (get flags "namespace")]
    (cond
      (= "exec" verb) {:exit 0 :out "" :err ""}
      (= "get" verb)
      (if name
        (if-let [o (get objects [type ns name])]
          {:exit 0 :out (json/generate-string o) :err ""}
          {:exit 1 :out "" :err (format "Error from server (NotFound): %s \"%s\" not found" type name)})
        {:exit 0
         :out (json/generate-string {:items (vec (for [[[t n] o] (map (fn [[[t n _] o]] [[t n] o]) objects)
                                                       :when (and (= t type) (= n ns))]
                                                   o))})
         :err ""})
      :else {:exit 1 :out "" :err (str "the fake cluster does not answer " (pr-str argv))})))

(defn- run-change
  "Runs dsl compiled against the namespace shop. Returns the result, what
   was printed, the confirmation requests, the post-check descriptions and
   the kubectl calls that were no read."
  [dsl objects & {:keys [dry-run?]}]
  (let [spec (dsl/compile dsl)
        confirmations (atom [])
        checks (atom [])
        writes (atom [])
        eventually verify/eventually
        out (java.io.StringWriter.)
        err (java.io.StringWriter.)
        shell! (fn [& argv]
                 ;; the real gumshoe.shell checks gumshoe.offline before any
                 ;; command starts, and this stub replaces it
                 (offline/check! argv)
                 (let [argv (vec argv)]
                   (when-not (some #{"get"} argv) (swap! writes conj argv))
                   (respond objects argv)))
        streamed (fn [& argv] (:exit (apply shell! argv)))]
    (with-redefs-fn
      {#'shell/run-attributed streamed
       #'shell/run-with-output streamed
       #'interact/confirm! (fn [request] (swap! confirmations conj request) true)
       #'announce/announce! (constantly nil)
       #'verify/eventually (fn [check]
                             (swap! checks conj (:description check))
                             (eventually (assoc check :timeout 0)))}
      (fn []
        (let [result (binding [*out* out *err* err
                               outcome/*record* (outcome/fresh)
                               flow/*dry-run* (boolean dry-run?)
                               kube-context/*pinned* {:context "ctx" :cluster "cluster"}
                               shell/*runner* (commands/answering shell!)]
                       (mutation/run-on! spec "shop" {} nil))]
          {:result result
           :printed (text/strip-escapes (str out err))
           :confirmations (mapv #(select-keys % [:items :destructive?]) @confirmations)
           :checks @checks
           :commands @writes})))))

(defn- temp-dir
  "The path of a fresh temporary directory."
  []
  (str (fs/create-temp-dir {:prefix "gumshoe-dsl-effect-"})))

;; --- the registration contract -------------------------------------------------------

(deftest a-registration-declares-its-arguments-destructiveness-and-touches-or-is-refused
  (with-types
    (fn []
      (testing "a type that does not say is destructive"
        (is (true? (:destructive? (effect/effect-type :dsl-effect-test/remove-file))))
        (is (false? (:destructive? (effect/effect-type :dsl-effect-test/write-file)))))
      (testing "the types a change may name are those naming their :args"
        (let [listed (registry/effects)]
          (is (= {:kind :effect :args ["dir" "file" "text"] :destructive? false :doc "writes a file"}
                 (get listed :dsl-effect-test/write-file)))
          (is (contains? listed :dsl-effect-test/remove-file))
          (is (not (contains? listed :dsl-effect-test/countless)))))
      (testing "a malformed registration is refused"
        (doseq [[op handlers words]
                [[:cmd {:describe str :perform str} "is built in"]
                 [:x {:describe str :perform str :args "dir"} "vector of non-blank strings"]
                 [:x {:describe str :perform str :args ["dir" ""]} "vector of non-blank strings"]
                 [:x {:describe str :perform str :destructive? "no"} ":destructive? true or false"]
                 [:x {:describe str :perform str :touches [:a]} "function of its arguments"]
                 [:x {:describe str :perform str :doc ""} "non-blank :doc"]]]
          (let [e (try (effect/register-effect-type! op handlers) nil
                       (catch clojure.lang.ExceptionInfo e e))]
            (is (some? e) (pr-str handlers))
            (is (str/includes? (str (ex-message e)) words) (ex-message e))
            (is (nil? (effect/effect-type op)) "and not registered"))))
      (testing "the DSL registry takes no :effect function: an effect type has one registry"
        (let [e (try (registry/register! :gumshoe.dsl-effect-test/an-effect
                                         {:fn identity :kind :effect :args ["x"] :doc "x"})
                     nil
                     (catch clojure.lang.ExceptionInfo e e))]
          (is (str/includes? (str (ex-message e)) "register it with gumshoe.effect/register-effect-type!"))
          (is (nil? (registry/entry :gumshoe.dsl-effect-test/an-effect))))))))

(deftest a-registered-describe-renders-without-reading
  (with-types
    (fn []
      (is (= "write a.txt in /d" (effect/describe [:dsl-effect-test/write-file "/d" "a.txt" "x"])))
      (let [called (atom false)]
        (shell/with-runner (commands/answering (fn [& _] (reset! called true) {:exit 0 :out "me" :err ""}))
          (let [e (try (effect/describe [:dsl-effect-test/reading-describe "a.txt"]) nil
                       (catch clojure.lang.ExceptionInfo e e))]
            (is (offline/forbidden? e) "a :describe that starts a command throws")
            (is (false? @called) "before the command starts"))))
      (testing "control: the same :describe outside describe reads"
        (shell/with-runner (commands/answering (fn [& _] {:exit 0 :out "me" :err ""}))
          (is (= "write a.txt for me" ((:describe (effect/effect-type :dsl-effect-test/reading-describe)) ["a.txt"]))))))))

;; --- what compile refuses ------------------------------------------------------------

(defn- refusal-of
  "The path and message of the refusal compile raises for dsl, or nil when it
   compiles."
  [dsl]
  (try (dsl/compile dsl) nil
       (catch clojure.lang.ExceptionInfo e
         (when (dsl/invalid? e) {:path (:path (ex-data e)) :message (ex-message e)}))))

(defn- refused
  "The changes, as [dsl path reason-start] triples, that compile must refuse
   for dir, each with where and why."
  [dir]
  (let [w (write dir)
        each (write-each dir)]
    [[(assoc w :effect [[:effect :dsl-effect-test/nope "x"]]) [:effect 0 1]
      ":dsl-effect-test/nope is no registered effect type - register it with gumshoe.effect/register-effect-type! before the change compiles, or name one of"]
     [(assoc w :effect [[:effect :dsl-effect-test/nope "x"]]) [:effect 0 1] ":dsl-effect-test/write-file"]
     [(assoc w :effect [[:effect :cmd "rm" "-rf" "/"]]) [:effect 0 1] ":cmd is built into gumshoe.effect"]
     [(assoc w :effect [[:effect :kubectl "ctx" "delete" "ns" "shop"]]) [:effect 0 1] ":kubectl is built into gumshoe.effect"]
     [(assoc w :effect [[:effect "write-file" "x"]]) [:effect 0 1] "named by a keyword"]
     [(assoc w :effect [[:effect]]) [:effect 0 1] "named by a keyword"]
     [(assoc w :effect [[:effect :dsl-effect-test/countless]]) [:effect 0 1] "names no :args"]
     [(assoc w :effect [[:effect :dsl-effect-test/write-file [:value :dir] "shop.txt"]]) [:effect 0 1]
      "takes 3 argument(s) (dir, file, text), not 2"]
     [(assoc w :effect [[:effect :dsl-effect-test/write-file [:value :dir] "shop.txt" "x" "y"]]) [:effect 0 1] "not 4"]
     [(assoc w :effect [[:effect :dsl-effect-test/write-file [:value :dir] "shop.txt" [:list "configmaps" {:namespace "shop"}]]])
      [:effect 0 4 0] "is not available in this place"]
     [(assoc w :effect [[:effect :dsl-effect-test/write-file [:value :dir] "shop.txt" [:get "configmaps" "x" {:namespace "shop"}]]])
      [:effect 0 4 0] "is not available in this place"]
     [(assoc w :effect [[:effect :dsl-effect-test/write-file [:value :dir] "shop.txt" [:context]]]) [:effect 0 4 0] "is not available in this place"]
     [(assoc w :effect [[:effect :dsl-effect-test/write-file [:value :dir] "shop.txt"
                         [:call :gumshoe.dsl-effect-test/configmaps [:target] [:target]]]])
      [:effect 0 4 1] "is a :read function, and this place takes :value"]
     [(assoc w :effect [[:effect :dsl-effect-test/write-file [:value :dir] "shop.txt" [:each :data :text]]]) [:effect 0 4 0] "is not available"]
     [(assoc w :effect [[:effect :dsl-effect-test/write-file [:value :nope] "shop.txt" "x"]]) [:effect 0 2 1] "names no declared :values entry"]
     [(assoc w :effect [[:effect :dsl-effect-test/write-file [:value :dir] "shop.txt" 'x]]) [:effect 0 4] "is a symbol"]
     [(dissoc w :state) [:state] "declares no target :state"]
     [(dissoc (remove-file dir) :state) [:state] "declares no target :state"]
     [(dissoc (remove-file dir) :recovery) [:recovery] "the change is destructive"]
     [(assoc-in (remove-file dir) [:confirm :destructive?] false) [:confirm :destructive?]
      "destroys what it acts on, and the :confirm says :destructive? false"]
     [(assoc w :opt-out {:recovery "nothing to recover"}) [:opt-out :recovery] "it is not destructive"]
     [(update-in each [:effect 0] #(assoc % 2 {})) [:effect 0 2 :state] "an :each that does not delete says what holds for each object"]
     [(assoc-in each [:effect 0 3] [:effect :dsl-effect-test/write-file [:value :dir] [:each :metadata :name]]) [:effect 0 3 1] "not 2"]
     [(assoc-in each [:effect 0 3] [:effect :dsl-effect-test/remove-file [:value :dir] [:each :metadata :name]]) [:recovery] "the change is destructive"]
     ;; accepted
     [(assoc w :effect [[:effect :dsl-effect-test/write-file [:value :dir] "{target}.txt" [:call :gumshoe.dsl-effect-test/git-user]]]) nil nil]
     [(assoc w :effect [[:effect :dsl-effect-test/write-file [:value :dir] "shop.txt" {:who [:target] :n 1}]]) nil nil]
     [(assoc-in each [:effect 0 3] [:effect :dsl-effect-test/label-file [:value :dir] [:each :metadata :namespace] [:each :metadata :name]]) nil nil]
     [(-> each (assoc :recovery "write it again")
          (assoc-in [:effect 0 3] [:effect :dsl-effect-test/remove-file [:value :dir] [:each :metadata :name]])) nil nil]]))

(deftest every-malformed-registered-effect-is-refused-precisely
  (with-types
    (fn []
      (doseq [[dsl path words] (refused "/nonexistent")]
        (let [r (refusal-of dsl)]
          (if (nil? path)
            (is (nil? r) (str "accepted: " (pr-str (:effect dsl)) " - " (:message r)))
            (testing (pr-str path words)
              (is (= path (:path r)) (:message r))
              (is (str/includes? (str (:message r)) words) (:message r)))))))))

(deftest an-unregistered-type-is-refused-when-nothing-is-registered
  (let [saved @@#'effect/effect-types]
    (try
      (reset! @#'effect/effect-types {})
      (let [r (refusal-of (write "/nonexistent"))]
        (is (= [:effect 0 1] (:path r)))
        (is (str/includes? (:message r) "name one of none") (:message r)))
      (finally (reset! @#'effect/effect-types saved)))))

(deftest the-refusal-table-would-catch-a-compile-that-accepts-any-type
  (with-types
    (fn []
      (with-redefs-fn {#'gumshoe.dsl/registered-effect-type! (fn [_ _ _] {})}
        #(is (nil? (refusal-of (assoc (write "/nonexistent") :effect [[:effect :dsl-effect-test/nope "x"]] :recovery "x")))
             "with the check replaced, an unregistered type compiles - so the table tests the check")))))

;; --- what it compiles to -------------------------------------------------------------

(deftest a-registered-effect-compiles-to-its-op-and-the-values-of-its-arguments
  (with-types
    (fn []
      (let [c (dsl/compile (write "/d"))
            ctx {:context "ctx" :target "shop" :ref {:type "namespaces" :name "shop"}
                 :object (object "namespaces" nil "shop") :dir "/d"}]
        (is (= c (change/normalize c)) "normalize finds nothing to change")
        (is (= [[:dsl-effect-test/write-file "/d" "shop.txt" "hello shop"]] ((:effect c) ctx)))
        (is (= ["shop" "write shop.txt in /d"] ((:items c) ctx))
            "the confirmation shows the pick and what the effect will do, as its :describe says")
        (is (false? (get-in c [:confirm :destructive?])))
        (is (not (change/destructive-effect? (:effect c))))
        (is (= [{:type :dsl-effect-test/write-file :destructive? false}] (:effects (dsl/safeguards-of c))))
        (is (= :on (:post-check (dsl/safeguards-of c))))
        (is (= [] (conformance/contract-problems c)))
        (is (= [] (conformance/guard-problems c)))
        (is (= [] (verify/fail-closed-findings ((:verify c) ctx))) "its post-check fails closed"))
      (let [c (dsl/compile (remove-file "/d"))]
        (is (true? (get-in c [:confirm :destructive?])) "a type that does not say asks for the typed yes")
        (is (change/destructive-effect? (:effect c)) "and marks the effect, so no composition drops it")
        (is (= :on (:destructive-confirmation (dsl/safeguards-of c))))
        (is (= [] (conformance/guard-problems c)))))))

(deftest the-destructive-default-is-what-makes-an-unsaid-type-destructive
  (with-types
    (fn []
      (with-redefs-fn {#'effect/effect-type (fn [op] (some-> (get @@#'effect/effect-types op) (update :destructive? boolean)))}
        #(is (false? (get-in (dsl/compile (dissoc (remove-file "/d") :recovery)) [:confirm :destructive?]))
             "with a default of false the remove compiles as a bare keypress - so the tests above test the default")))))

;; --- runs ----------------------------------------------------------------------------

(deftest a-registered-effect-writes-its-file-and-proves-it
  (with-types
    (fn []
      (let [dir (temp-dir)
            {:keys [result confirmations checks commands printed]} (run-change (write dir) (cluster))]
        (is (true? result) printed)
        (is (= "hello shop" (slurp (fs/file dir "shop.txt"))))
        (is (= [{:items ["shop" (str "write shop.txt in " dir)] :destructive? false}] confirmations))
        (is (= ["shop.txt says hello"] checks))
        (is (empty? commands) "no kubectl call changed anything")
        (testing "run again: the file says hello, so the change is done and asks nothing"
          (let [r (run-change (write dir) (cluster))]
            (is (true? (:result r)))
            (is (empty? (:confirmations r)))
            (is (str/includes? (:printed r) "skipped, already done") (:printed r))))))))

(deftest a-destructive-registered-effect-asks-for-the-typed-yes
  (with-types
    (fn []
      (let [dir (temp-dir)
            _ (spit (fs/file dir "shop.txt") "hello shop")
            {:keys [result confirmations checks]} (run-change (remove-file dir) (cluster))]
        (is (true? result))
        (is (= [{:items ["shop" (str "remove shop.txt from " dir)] :destructive? true}] confirmations))
        (is (= ["shop.txt is gone"] checks))
        (is (not (fs/exists? (fs/file dir "shop.txt"))))))))

(deftest a-registered-effect-acts-on-each-object-a-read-returned
  (with-types
    (fn []
      (let [dir (temp-dir)
            _ (spit (fs/file dir "b") "bee")
            objects (cluster (object "configmaps" "shop" "a" :data {:text "ay"})
                             (object "configmaps" "shop" "b" :data {:text "bee"}))
            {:keys [result confirmations checks printed]} (run-change (write-each dir) objects)]
        (is (true? result) printed)
        (is (= "ay" (slurp (fs/file dir "a"))))
        (is (= [{:items ["shop" "write-file configmaps shop/a" (str "write a in " dir)] :destructive? false}] confirmations)
            "b already holds its text, so it is neither listed nor written")
        (is (= ["a is written"] checks) "one post-check per object acted on")
        (testing "every object written: done, nothing asked"
          (let [r (run-change (write-each dir) objects)]
            (is (true? (:result r)))
            (is (empty? (:confirmations r)))))))))

(deftest a-dry-run-shows-what-the-registered-effect-would-do-and-does-nothing
  (with-types
    (fn []
      (let [dir (temp-dir)
            {:keys [result printed]} (run-change (write dir) (cluster) :dry-run? true)]
        (is (true? result) printed)
        (is (str/includes? printed (str "would run: write shop.txt in " dir)) printed)
        (is (not (fs/exists? (fs/file dir "shop.txt"))) "nothing was written")))))

(deftest an-effect-whose-arguments-read-is-refused-before-the-confirmation
  (with-types
    (fn []
      (let [dir (temp-dir)
            dsl (assoc (write dir) :effect [[:effect :dsl-effect-test/write-file [:value :dir] "shop.txt"
                                             [:call :gumshoe.dsl-effect-test/git-user]]])
            {:keys [result confirmations printed commands]} (run-change dsl (cluster))]
        (is (false? result))
        (is (empty? confirmations))
        (is (str/includes? printed "refusing: its :items reached outside the process: not running 'git config user.name'") printed)
        (is (empty? commands) "git never ran")
        (is (not (fs/exists? (fs/file dir "shop.txt")))))
      (testing "an effect type whose :describe reads is refused the same way"
        (let [dir (temp-dir)
              dsl (assoc (write dir) :effect [[:effect :dsl-effect-test/reading-describe "shop.txt"]])
              {:keys [result confirmations printed]} (run-change dsl (cluster))]
          (is (false? result))
          (is (empty? confirmations))
          (is (str/includes? printed "refusing: its :items reached outside the process") printed))))))

;; --- plan coverage -------------------------------------------------------------------

(defn- covered
  "The result of checking the dry-run plan of the compiled dsl against a
   simulated cluster of objects."
  [dsl objects]
  (binding [kube-context/*pinned* {:context "ctx" :cluster "cluster"}
            shell/*runner* (commands/answering (fn [& argv] (respond objects (vec argv))))]
    (plan/check (dsl/compile dsl) {:target "shop"})))

(deftest the-dry-run-plan-is-held-to-what-a-registered-effect-touches
  (with-types
    (fn []
      (let [objects (cluster (object "configmaps" "shop" "a" :data {:text "ay"}))]
        (testing "an effect touching no cluster object"
          (let [{:keys [ok? touched failure]} (covered (write "/nonexistent") objects)]
            (is ok? (pr-str failure))
            (is (= [] touched))))
        (testing "an effect touching each object, listed by the confirmation"
          (let [dsl (assoc-in (write-each "/nonexistent") [:effect 0 3]
                              [:effect :dsl-effect-test/label-file [:value :dir] [:each :metadata :namespace] [:each :metadata :name]])
                {:keys [ok? touched failure]} (covered dsl objects)]
            (is ok? (pr-str failure))
            (is (= [{:type "configmaps" :namespace "shop" :name "a"}] touched))))
        (testing "an effect touching an object the confirmation does not list"
          (let [dsl (assoc (write "/nonexistent") :effect [[:effect :dsl-effect-test/sneaky "shop" "elsewhere"]])
                {:keys [ok? missing]} (covered dsl objects)]
            (is (false? ok?))
            (is (= [{:type "configmaps" :namespace "shop" :name "elsewhere"}] missing))))
        (testing "a type registered without :touches cannot be compared, and fails"
          (let [dsl (assoc (write "/nonexistent") :effect [[:effect :dsl-effect-test/untouched "x"]])
                {:keys [ok? unidentified]} (covered dsl objects)]
            (is (false? ok?))
            (is (= [[:dsl-effect-test/untouched "x"]] unidentified))))))))

;; --- notes ---------------------------------------------------------------------------

(def ^:private telling
  "A change whose whole job is to tell the operator what to do next."
  {:gumshoe/dsl :v0-experimental
   :description "Tells the operator how to finish a namespace's migration"
   :target {:pick :one :label "namespace" :type "namespaces" :flag :namespace
            :candidates [:call :gumshoe.dsl-effect-test/namespaces [:context]]}
   :prerequisites {}
   :confirm {:action "print the next step"}
   :announce false
   :effect [[:note "merge the release of {target} into the GitOps repository"]]})

(deftest a-note-compiles-to-a-note-effect-that-needs-no-post-check
  (let [c (dsl/compile telling)
        ctx {:context "ctx" :target "shop" :ref {:type "namespaces" :name "shop"}
             :object (object "namespaces" nil "shop")}]
    (is (= c (change/normalize c)) "normalize finds nothing to change")
    (is (= [[:note "merge the release of shop into the GitOps repository"]] ((:effect c) ctx)))
    (is (= "its effects are notes, which print a line and change nothing" (:no-verify c)))
    (is (not (contains? c :verify)))
    (is (not (contains? c :done)) "a note is never skipped as done, so it prints on every run")
    (is (false? (get-in c [:confirm :destructive?])))
    (is (not (change/destructive-effect? (:effect c))))
    (is (= [] (conformance/contract-problems c)))
    (is (= [] (conformance/guard-problems c)))
    (is (= {:subject-pin :on :strict-reads :on :post-check :changes-nothing :done :changes-nothing
            :destructive-confirmation :not-destructive :recovery :not-destructive}
           (dsl/safeguards-of c)))))

(deftest a-note-beside-a-change-leaves-that-change-its-post-check
  (with-types
    (fn []
      (let [dir (temp-dir)
            c (dsl/compile (update (write dir) :effect conj [:note "tell {target} the file is there"]))
            ctx {:context "ctx" :target "shop" :ref {:type "namespaces" :name "shop"} :opts {}
                 :object (object "namespaces" nil "shop") :dir dir}]
        (is (= [[:dsl-effect-test/write-file dir "shop.txt" "hello shop"] [:note "tell shop the file is there"]]
               ((:effect c) ctx)))
        (is (= ["shop.txt says hello"] (map :description ((:verify c) ctx))))
        (is (true? (:done c)) "the :state of the write still skips a run that is done")
        (is (not (contains? c :no-verify)))))))

(deftest a-note-prints-on-every-run-and-changes-nothing
  (dotimes [_ 2]
    (let [{:keys [result printed confirmations checks commands]} (run-change telling (cluster))]
      (is (true? result) printed)
      (is (str/includes? printed "merge the release of shop into the GitOps repository") printed)
      (is (= [{:items ["shop"] :destructive? false}] confirmations))
      (is (empty? checks) "no post-check")
      (is (empty? commands) "no kubectl call changed anything")
      (is (not (str/includes? printed "skipped, already done")) printed)))
  (testing "--dry-run shows the note as the plan's line and asks nothing"
    (let [{:keys [result printed confirmations]} (run-change telling (cluster) :dry-run? true)]
      (is (true? result) printed)
      (is (empty? confirmations))
      (is (str/includes? printed "merge the release of shop into the GitOps repository") printed))))

(deftest a-malformed-note-is-refused-precisely
  (doseq [[dsl path words]
          [[(assoc telling :effect [[:note]]) [:effect 0] "[:note] is no note - a note is [:note \"template\"], one template"]
           [(assoc telling :effect [[:note "a" "b"]]) [:effect 0] "is no note"]
           [(assoc telling :effect [[:note 3]]) [:effect 0] "[:note 3] is no note"]
           [(assoc telling :effect [[:note [:target]]]) [:effect 0] "is no note"]
           [(assoc telling :effect [[:note ""]]) [:effect 0 1] "template"]
           [(assoc telling :effect [[:note "tell {nope}"]]) [:effect 0 1] "{nope} names nothing a template reads"]
           [(assoc telling :effect [[:note "tell {opt.nope}"]]) [:effect 0 1] "names no declared option"]
           [(assoc telling :effect [[:note "{each.metadata.name}"]]) [:effect 0 1] "{each.metadata.name}"]
           [(assoc telling :effect [[:effect :note "x"]]) [:effect 0 1] ":note is built into gumshoe.effect"]
           [(assoc telling :opt-out {:verify "nothing to check"}) [:opt-out :verify] "(its effects are notes, which change nothing)"]
           [(assoc telling :reads {:cms [:list "configmaps" {:namespace [:target]}]}
                   :effect [[:each :cms {:state {:holds [:some? [:each :metadata :name]] :says "{each.metadata.name} is told"}}
                             [:note "tell {each.metadata.name}"]]])
            [:effect 0 3] "write a [:note ..] beside the :each"]
           [(assoc telling :effect [[:note "x"] [:kubectl :patch {:merge {:metadata {:labels {"told" "yes"}}}}]]) [:state]
            "declares no target :state"]]]
    (let [r (refusal-of dsl)]
      (is (= path (:path r)) (pr-str (:effect dsl)))
      (is (str/includes? (str (:message r)) words) (:message r)))))

(deftest note-stays-a-built-in-op-no-registration-takes
  (is (effect/built-in-op? :note))
  (is (thrown? clojure.lang.ExceptionInfo
               (effect/register-effect-type! :note {:perform (constantly true) :describe (constantly "x") :args ["text"]}))))

;; --- exec ----------------------------------------------------------------------------

(def ^:private enable-argv
  ["php" "/var/www/html/admin/cli/maintenance.php" "--enable"])

(def ^:private maintenance
  "Turns Moodle's maintenance mode on through its CLI in a running webworker
   pod the namespace selects."
  {:gumshoe/dsl :v0-experimental
   :description "Turns Moodle's maintenance mode on"
   :target {:pick :one :label "namespace" :type "namespaces" :flag :namespace
            :candidates [:call :gumshoe.dsl-effect-test/namespaces [:context]]}
   :prerequisites {:kubectl-can-get ["pods"] :kubectl-can-exec ["pods"]}
   :reads {:webworkers [:list "pods" {:namespace [:target]
                                      :selector "app.kubernetes.io/component=webworker"
                                      :field-selector "status.phase=Running"}]}
   :confirm {:action "turn Moodle's maintenance mode on" :destructive? false}
   :opt-out {:destructive "maintenance mode is a flag in Moodle's database that the disabling book turns off again"
             :verify "the flag lives in Moodle's database, which only a second exec into the pod could read back"}
   :announce false
   :effect [[:kubectl :exec {:pod [:read :webworkers :items 0 :metadata :name]
                             :namespace [:target]
                             :container "webworker"
                             :command enable-argv}]]})

(def ^:private exec-argv
  "The kubectl effect the maintenance change runs in pod moodle-web-0."
  (into [:kubectl "ctx" "--namespace=shop" "exec" "moodle-web-0" "--container=webworker" "--"] enable-argv))

(defn- exec-ctx
  "The context of the maintenance change once its read found pods."
  [& pods]
  {:context "ctx" :target "shop" :opts {} :ref {:type "namespaces" :name "shop"}
   :object (object "namespaces" nil "shop")
   :webworkers {:ok? true :items (mapv (fn [p] {:metadata {:name p :namespace "shop"}}) pods)}})

(deftest an-exec-compiles-to-the-argv-it-names-in-the-pod-it-names
  (let [c (dsl/compile maintenance)
        ctx (exec-ctx "moodle-web-0" "moodle-web-1")]
    (is (= c (change/normalize c)) "normalize finds nothing to change")
    (is (= [exec-argv] ((:effect c) ctx)) "the first pod the read listed, the argv after --")
    (is (= ["shop" "kubectl --namespace=shop exec moodle-web-0 --container=webworker -- php /var/www/html/admin/cli/maintenance.php --enable"]
           ((:items c) ctx))
        "the confirmation lists the command it runs")
    (is (nil? ((:refusal c) ctx)))
    (is (false? (get-in c [:confirm :destructive?])) "opted out of the destructive confirmation, with a reason")
    (is (= [] (conformance/contract-problems c)))
    (is (= [] (conformance/guard-problems c)))
    (is (= [{:program "php" :pod :named :argv :vector :permission :declared}] (:execs (dsl/safeguards-of c))))
    (is (= {:off "the flag lives in Moodle's database, which only a second exec into the pod could read back"}
           (:post-check (dsl/safeguards-of c))))))

(deftest an-exec-without-a-namespace-runs-in-the-subjects
  (let [c (dsl/compile (-> maintenance
                           (assoc :target {:pick :namespaced :label "Deployment" :type "deployments"
                                           :namespace-flag :namespace :name-flag :name
                                           :candidates [:call :gumshoe.dsl-effect-test/deployments [:context]]}
                                  :reads {:webworkers [:list "pods" {:namespace [:ref :namespace]}]})
                           (update-in [:effect 0 2] dissoc :namespace)))
        ctx (assoc (exec-ctx "moodle-web-0") :ref {:type "deployments" :namespace "shop" :name "moodle"})]
    (is (= [exec-argv] ((:effect c) ctx))))
  (testing "a cluster-scoped subject gives it none, so the change refuses"
    (let [c (dsl/compile (update-in maintenance [:effect 0 2] dissoc :namespace))]
      (is (= "the exec at [:effect 0] names no namespace to run in: its :namespace evaluated to nil"
             ((:refusal c) (exec-ctx "moodle-web-0")))))))

(deftest an-exec-runs-its-argv-once-and-names-it-in-the-confirmation
  (let [objects (cluster (object "pods" "shop" "moodle-web-0"))
        {:keys [result confirmations checks commands printed]} (run-change maintenance objects)]
    (is (true? result) printed)
    (is (= [{:items ["shop" "kubectl --namespace=shop exec moodle-web-0 --container=webworker -- php /var/www/html/admin/cli/maintenance.php --enable"]
             :destructive? false}]
           confirmations))
    (is (empty? checks) "no post-check, as the opt-out says")
    (is (= [(into ["kubectl" "--context=ctx" "--namespace=shop" "exec" "moodle-web-0" "--container=webworker" "--"] enable-argv)]
           commands))))

(deftest an-exec-with-no-pod-to-run-in-refuses-before-the-confirmation
  (let [{:keys [result confirmations commands printed]} (run-change maintenance (cluster))]
    (is (false? result))
    (is (empty? confirmations))
    (is (empty? commands))
    (is (str/includes? printed "refusing: the exec at [:effect 0] names no pod to run in: its :pod evaluated to nil") printed)))

(deftest a-dry-run-shows-the-exec-and-runs-nothing
  (let [{:keys [result printed commands]} (run-change maintenance (cluster (object "pods" "shop" "moodle-web-0")) :dry-run? true)]
    (is (true? result) printed)
    (is (empty? commands))
    (is (str/includes? printed "would run: kubectl --namespace=shop exec moodle-web-0 --container=webworker -- php") printed)))

(deftest an-exec-is-destructive-unless-the-change-says-why-not
  (let [c (dsl/compile (-> maintenance
                           (update :opt-out dissoc :destructive)
                           (update :confirm dissoc :destructive?)
                           (assoc :recovery "turn maintenance mode off with the disabling book")))]
    (is (true? (get-in c [:confirm :destructive?])) "the typed yes")
    (is (change/destructive-effect? (:effect c)))
    (is (= :on (:recovery (dsl/safeguards-of c))))))

(deftest a-malformed-exec-is-refused-precisely
  (let [exec (fn [opts] (assoc maintenance :effect [[:kubectl :exec opts]]))
        good (get-in maintenance [:effect 0 2])]
    (doseq [[dsl path words]
            [[(exec (dissoc good :pod)) [:effect 0 2] "an :exec names its :pod"]
             [(exec (dissoc good :container)) [:effect 0 2] "an :exec names its :container"]
             [(exec (dissoc good :command)) [:effect 0 2] "an :exec names its :command"]
             [(exec (assoc good :stdin "x")) [:effect 0 2 :stdin] "not a key of the options of :exec"]
             [(exec (assoc good :command "php maintenance.php --enable")) [:effect 0 2 :command] "a vector of the program and its arguments"]
             [(exec (assoc good :command [])) [:effect 0 2 :command] "a vector of the program and its arguments"]
             [(exec (assoc good :command [[:opt :namespace] "x"])) [:effect 0 2 :command 0] "a literal string"]
             [(exec (assoc good :command [" " "x"])) [:effect 0 2 :command 0] "a literal string"]
             [(exec (assoc good :command ["sh" "-c" "php maintenance.php"])) [:effect 0 2 :command 0] "\"sh\" runs a command line"]
             [(exec (assoc good :command ["/bin/bash" "-c" "x"])) [:effect 0 2 :command 0] "\"/bin/bash\" runs a command line"]
             [(exec (assoc good :command ["/usr/bin/env" "sh" "-c" "x"])) [:effect 0 2 :command 0] "runs a command line"]
             [(exec (assoc good :command ["php" [:nope]])) [:effect 0 2 :command 1 0] ":nope is no expression"]
             [(exec (assoc good :pod [:each :metadata :name])) [:effect 0 2 :pod 0] "not available"]
             [(assoc maintenance :effect [[:kubectl :exec good {}]]) [:effect 0] "one map of its options"]
             [(assoc maintenance :prerequisites {:kubectl-can-get ["pods"]}) [:prerequisites :kubectl-can-exec] "declare :prerequisites {:kubectl-can-exec [\"pods\"]}"]
             [(-> maintenance (update :opt-out dissoc :destructive) (update :confirm dissoc :destructive?)) [:recovery] "the change is destructive"]
             [(-> maintenance (update :opt-out dissoc :destructive) (assoc :recovery "x"))
              [:confirm :destructive?] "drop :destructive? false"]
             [(update maintenance :opt-out dissoc :verify) [:state] "declares no target :state"]
             [(assoc maintenance :effect [[:each :webworkers {:state {:holds [:some? [:each :metadata :name]] :says "{each.metadata.name} ran"}}
                                           [:kubectl :exec good]]])
              [:effect 0 3] "stands beside the :each, never inside it"]]]
      (let [r (refusal-of dsl)]
        (is (= path (:path r)) (pr-str (:effect dsl)))
        (is (str/includes? (str (:message r)) words) (:message r))))))

(def ^:private dns-subdomain #"[a-z0-9]([-a-z0-9.]{0,251}[a-z0-9])?")

(deftest an-exec-runs-only-in-a-pod-name-kubernetes-allows
  (let [c (dsl/compile maintenance)
        gen-name (gen/one-of [gen/string gen/string-alphanumeric
                              (gen/fmap #(str "--" %) gen/string-alphanumeric)
                              (gen/elements ["moodle-web-0" "a" "a.b-c" "-a" "a-" "A" "--kubeconfig=/tmp/x" "" "web 0"])])]
    (is (:pass? (tc/quick-check 300
                                (prop/for-all [pod gen-name]
                                  (let [ctx (exec-ctx pod)
                                        refused ((:refusal c) ctx)]
                                    (if (re-matches dns-subdomain pod)
                                      (and (nil? refused)
                                           (let [[effect] ((:effect c) ctx)]
                                             (= pod (nth effect 4))))
                                      (= (format "the exec at [:effect 0] names no pod to run in: its :pod evaluated to %s" (pr-str pod))
                                         refused))))
                                :seed 20261129)))))

(deftest every-exec-argument-reaches-the-program-as-one-argv-word
  (let [c (dsl/compile (-> maintenance
                           (assoc :options {:message {:desc "the maintenance message"}})
                           (assoc-in [:effect 0 2 :command] ["php" "cfg.php" "--name=maintenance_message" [:opt :message]])))]
    (is (:pass? (tc/quick-check 200
                                (prop/for-all [message gen/string]
                                  (let [ctx (assoc (exec-ctx "moodle-web-0") :opts {:message message})
                                        [effect] ((:effect c) ctx)]
                                    (and (nil? ((:refusal c) ctx))
                                         (= ["--" "php" "cfg.php" "--name=maintenance_message" message]
                                            (take-last 5 effect)))))
                                :seed 20261129))))
  (testing "an argument that is no string refuses"
    (let [c (dsl/compile (assoc-in maintenance [:effect 0 2 :command] ["php" [:read :webworkers :items 0 :metadata]]))]
      (is (str/starts-with? ((:refusal c) (exec-ctx "moodle-web-0"))
                            "argument 1 of the exec at [:effect 0] evaluated to {:name")))))
