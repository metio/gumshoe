;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns gumshoe.detective-kube-context-test
  "A detective book's :kube-context is resolved once from the kubeconfig,
   refused before anything is read when the kubeconfig does not hold it,
   and pinned, so the prerequisite checklist, the cluster-capability check,
   every evidence read, the cluster the evidence and the report name and
   the drill-down all name the same context. The in-process tests answer
   every program from an in-memory kubeconfig and record every argv; the
   fresh-bb tests run a whole book against a fake kubectl on PATH."
  (:require [babashka.fs :as fs]
            [babashka.process :as process]
            [briko.json :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [gumshoe.detective :as detective]
            [gumshoe.dsl :as dsl]
            [gumshoe.inputs :as inputs]
            [gumshoe.kube-context :as kube-context]
            [gumshoe.runbook :as runbook]
            [gumshoe.shell :as shell]
            [gumshoe.summary :as summary]
            [gumshoe.testing.commands :as commands]))

;; --- the fake kubeconfig and cluster ----------------------------------------------

(def ^:private kubeconfig
  {:kind "Config"
   :current-context "laptop"
   :contexts [{:name "laptop" :context {:cluster "kind-laptop" :user "me"}}
              {:name "prod" :context {:cluster "kube.prod.example" :user "ops"}}]
   :clusters [{:name "kind-laptop" :cluster {:server "https://127.0.0.1:6443"}}
              {:name "kube.prod.example" :cluster {:server "https://prod.invalid"}}]
   :users [{:name "me" :user {:token "REDACTED"}} {:name "ops" :user {:token "REDACTED"}}]})

(def ^:private prod
  {:context "prod" :cluster "kube.prod.example" :announce-as "kube.prod.example"})

(defn- minified
  [config]
  (let [current (:current-context config)]
    (assoc config :contexts (filterv #(= current (:name %)) (:contexts config)))))

(defn- answer
  "The fake programs' answer to argv for the kubeconfig in config."
  [config argv]
  (let [args (vec argv)]
    (cond
      (= args ["kubectl" "config" "view" "--minify" "--output" "json"])
      {:exit 0 :out (json/write-string (minified @config)) :err ""}

      (= args ["kubectl" "config" "view" "--output" "json"])
      {:exit 0 :out (json/write-string @config) :err ""}

      (and (= "kubectl" (first args)) (some #{"get"} args))
      {:exit 0 :out (json/write-string {:kind "List" :items []}) :err ""}

      :else {:exit 0 :out "" :err ""})))

(defn- recorded
  "Runs (f) against the fake programs and returns {:result :calls :out}.
   `on-call` is called with each argv and the kubeconfig atom once the
   argv is answered, so a test can switch the kubeconfig mid-run."
  ([f] (recorded {} f))
  ([{:keys [on-call]} f]
   (let [config (atom kubeconfig)
         calls (atom [])
         out (java.io.StringWriter.)
         execute (fn [& argv]
                   (swap! calls conj (vec argv))
                   (let [answered (answer config argv)]
                     (when on-call (on-call (vec argv) config))
                     answered))
         result (binding [*out* out *err* out]
                  (shell/with-runner (commands/answering execute)
                    (f)))]
     {:result result :calls @calls :out (str out)})))

(defn- config-reads
  [calls]
  (filter #(= ["kubectl" "config" "view"] (take 3 %)) calls))

(defn- cluster-calls
  "Every kubectl argv that talks to a cluster: all but the kubeconfig reads."
  [calls]
  (remove #(= ["kubectl" "config" "view"] (take 3 %)) (filter #(= "kubectl" (first %)) calls)))

(defn- stray-contexts
  "The argv among calls that do not carry exactly one --context naming context."
  [calls context]
  (remove #(= [(str "--context=" context)] (filter (fn [a] (str/starts-with? a "--context=")) %)) calls))

;; --- the book under test -----------------------------------------------------------

(def ^:private from-flag (fn [opts] (:context opts)))

(defn- cluster-reporter
  "A detective reading nodes that reports the cluster its evidence names
   into seen and as an info finding."
  [seen]
  {:name "cluster-reporter"
   :description "names the cluster its evidence came from"
   :requires ["nodes"]
   :detect (fn [evidence]
             (swap! seen conj (get evidence "cluster"))
             [{:severity :info :component "cluster" :summary (str "cluster=" (get evidence "cluster"))}])})

(defn- book-config
  "The config detective/book hands runbook/execute! for spec."
  [spec]
  (binding [runbook/*loading* true] (detective/book spec)))

(defn- run-action
  "Runs the action of the book built from spec with opts, inside a run
   pinned to pinned (nil for none), as runbook/execute! runs it."
  [spec opts pinned]
  (let [{:keys [action]} (book-config spec)]
    (binding [kube-context/*pinned* pinned]
      (action opts nil))))

;; --- the seam's pure parts ---------------------------------------------------------

(deftest a-declaration-is-a-function-or-absent
  (is (nil? (kube-context/declaration-refusal nil)))
  (is (nil? (kube-context/declaration-refusal from-flag)))
  (is (nil? (kube-context/declaration-refusal (constantly nil))))
  (doseq [bad ["prod" :prod {:context "prod"} ["prod"] 1]]
    (testing (pr-str bad)
      (is (= (format ":kube-context is (fn [opts] -> a kube context name or nil), not %s" (pr-str bad))
             (kube-context/declaration-refusal bad))))))

(deftest pin-without-a-declaration-pins-nothing-and-reads-nothing
  (let [{:keys [result calls]} (recorded #(kube-context/pin nil {:context "prod"}))]
    (is (nil? result))
    (is (empty? calls))))

(deftest pin-resolves-the-named-context-from-one-kubeconfig-read
  (doseq [[flag expected argv] [["prod" prod ["kubectl" "config" "view" "--output" "json"]]
                                [nil {:context "laptop" :cluster "kind-laptop" :announce-as "kind-laptop"}
                                 ["kubectl" "config" "view" "--minify" "--output" "json"]]]]
    (testing (pr-str flag)
      (let [{:keys [result calls]} (recorded #(kube-context/pin from-flag {:context flag}))]
        (is (= {:connection expected} result))
        (is (= [argv] calls) "one kubeconfig read and nothing else")))))

(deftest pin-refuses-a-name-the-kubeconfig-does-not-hold
  (doseq [[flag why] [["nope" "the kubeconfig has no kube context named nope"]
                      ["Prod" "the kubeconfig has no kube context named Prod"]
                      ["" "the kube context must be a non-blank name, not \"\""]
                      ["  " "the kube context must be a non-blank name, not \"  \""]]]
    (testing (pr-str flag)
      (let [{:keys [result calls]} (recorded #(kube-context/pin from-flag {:context flag}))]
        (is (= {:refusal why} result))
        (is (empty? (cluster-calls calls)) "no cluster is contacted")))))

(deftest pin-is-the-same-resolution-as-the-harness-makes
  (doseq [flag ["prod" "nope" nil]]
    (let [opts {:context flag}
          pinned (:result (recorded #(kube-context/pin from-flag opts)))
          resolved (:result (recorded #(kube-context/resolve (kube-context/named from-flag opts))))]
      (is (= resolved pinned) (pr-str flag)))))

(deftest the-current-context-and-cluster-are-the-pinned-ones
  (testing "a pinned run answers from the pin and reads no kubeconfig"
    (let [{:keys [result calls]} (recorded #(binding [kube-context/*pinned* prod]
                                              [(kube-context/current-context) (kube-context/current-cluster)]))]
      (is (= ["prod" "kube.prod.example"] result))
      (is (empty? calls))))
  (testing "a pin made where the kubeconfig named no current context stays nil"
    (let [{:keys [result calls]} (recorded #(binding [kube-context/*pinned* {:context nil :cluster nil}]
                                              [(kube-context/current-context) (kube-context/current-cluster)]))]
      (is (= [nil nil] result))
      (is (empty? calls) "the kubeconfig is not read again, so a switched one cannot answer")))
  (testing "a run that pinned nothing reads the kubeconfig's current context"
    (let [{:keys [result]} (recorded #(vector (kube-context/current-context) (kube-context/current-cluster)))]
      (is (= ["laptop" "kind-laptop"] result)))))

;; --- detective/book hands the seam to the harness ---------------------------------

(deftest the-book-hands-its-kube-context-to-the-harness
  (let [spec {:description "d" :detectives [(cluster-reporter (atom []))] :kube-context from-flag}]
    (is (= from-flag (:kube-context (book-config spec)))))
  (testing "a book without one pins nothing"
    (is (not (contains? (book-config {:description "d" :detectives [(cluster-reporter (atom []))]})
                        :kube-context)))
    (is (not (contains? (book-config {:description "d" :detectives [(cluster-reporter (atom []))] :kube-context nil})
                        :kube-context)))))

(deftest a-book-declaring-a-name-instead-of-a-function-fails-as-it-loads
  (doseq [bad ["prod" {:context "prod"}]]
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #":kube-context is \(fn \[opts\]"
                          (book-config {:description "d" :detectives [] :kube-context bad})))))

(deftest the-harness-sees-a-pinned-detective-as-pinned
  (let [config (book-config {:description "d" :detectives [] :kube-context from-flag
                             :prerequisites {:kubectl-can-get ["nodes"]}})]
    (is (= :pinned (runbook/cluster-access config prod)))
    (is (= :unresolved (runbook/cluster-access config {:context nil :cluster nil})))
    (is (= prod (:connection (runbook/pre-hook-context config {:connection prod})))))
  (testing "without :kube-context the same book reaches the cluster unpinned"
    (is (= :unpinned (runbook/cluster-access (book-config {:description "d" :detectives []
                                                           :prerequisites {:kubectl-can-get ["nodes"]}})
                                             nil)))))

;; --- every read and every name in the run is the pinned context --------------------

(deftest every-evidence-read-carries-the-pinned-context
  (let [seen (atom [])
        {:keys [calls out]} (recorded #(run-action {:description "d" :detectives [(cluster-reporter seen)]
                                                    :kube-context from-flag}
                                                   {:context "prod" :output "json"} prod))
        reads (cluster-calls calls)]
    (is (seq (filter #(some #{"nodes"} %) reads)) out)
    (is (empty? (stray-contexts reads "prod")) (pr-str (stray-contexts reads "prod")))
    (is (empty? (config-reads calls)) "the pinned run does not read the kubeconfig again")
    (testing "the evidence and the report name the pinned cluster"
      (is (= ["kube.prod.example"] @seen))
      (is (str/includes? out "cluster=kube.prod.example") out))))

(deftest a-collect-and-the-drill-down-get-the-pinned-context
  (let [contexts (atom [])
        detective {:name "rows" :description "rows" :requires ["rows"]
                   :detect (fn [evidence] [{:severity :info :component "c" :summary (str (get evidence "rows"))}])}
        spec {:description "d" :detectives [detective] :kube-context from-flag
              :around (fn [opts run] (swap! contexts conj [:around (kube-context/current-context)]) (run opts))
              :collect (fn [_] (swap! contexts conj [:collect (kube-context/current-context)]) {"rows" [1]})}
        drill (atom nil)]
    (with-redefs [detective/report-and-offer! (fn [context _ _ _ & _] (reset! drill (force context)) true)]
      (recorded #(run-action spec {:context "prod" :output "json"} prod)))
    (is (= [[:around "prod"] [:collect "prod"]] @contexts))
    (is (= "prod" @drill))))

(deftest a-kubeconfig-switched-mid-run-does-not-move-a-pinned-detective
  ;; the operator switches the current context while the evidence is read;
  ;; every later read and the cluster the report names stay on the pin
  (let [seen (atom [])
        {:keys [calls]} (recorded {:on-call (fn [argv config]
                                              (when (some #{"get"} argv)
                                                (swap! config assoc :current-context "laptop")))}
                                  #(run-action {:description "d" :detectives [(cluster-reporter seen)]
                                                :kube-context from-flag}
                                               {:context "prod" :output "json"} prod))]
    (is (empty? (stray-contexts (cluster-calls calls) "prod")))
    (is (= ["kube.prod.example"] @seen))))

(deftest an-unpinned-detective-still-reads-the-current-context
  (let [seen (atom [])
        {:keys [calls]} (recorded #(run-action {:description "d" :detectives [(cluster-reporter seen)]}
                                               {:output "json"} nil))]
    (is (empty? (stray-contexts (cluster-calls calls) "laptop")))
    (is (= ["kind-laptop"] @seen))))

(deftest a-reader-ignoring-the-pin-is-caught-by-the-property
  ;; positive control: a :collect that asks kubectl for the current context
  ;; itself reads the kubeconfig's current one, and the property names it
  (let [spec {:description "d" :kube-context from-flag
              :detectives [{:name "n" :description "n" :requires ["nodes"] :detect (constantly [])}]
              :collect (fn [_] {"nodes" (gumshoe.kubectl/get-all (gumshoe.kubectl/current-context) "nodes")})}
        {:keys [calls]} (recorded #(run-action spec {:context "prod" :output "json"} prod))]
    (is (seq (stray-contexts (cluster-calls calls) "prod")))))

(deftest the-cluster-every-other-reader-names-is-the-pinned-one
  (let [{:keys [result calls]} (recorded #(binding [kube-context/*pinned* prod]
                                            {:evidence (get (detective/collect-evidence! "prod" []) "cluster")
                                             :summary (get-in (#'summary/summary-of "t" []) [:meta :cluster])
                                             :signals (inputs/current-signals)
                                             :announcement (:cluster (#'runbook/announcement-data))}))]
    (is (= {:evidence "kube.prod.example"
            :summary "kube.prod.example"
            :signals {:kubernetes-cluster "kube.prod.example"}
            :announcement "kube.prod.example"}
           result))
    (is (empty? (config-reads calls)))))

(deftest the-prerequisites-of-a-pinned-detective-ask-about-the-pin
  (let [{:keys [result calls]}
        (recorded #(binding [kube-context/*pinned* prod]
                     (mapv (fn [[_ check]] (check))
                           (#'runbook/prerequisite-items {:kubectl-can-get ["nodes"] :cluster-capabilities []} {}))))
        asked (filter #(some #{"auth" "api-resources"} %) calls)]
    (is (every? :ok? result) (pr-str result))
    (is (some #(= "Kubernetes cluster: kube.prod.example" (:label %)) result))
    (is (seq asked))
    (is (empty? (stray-contexts asked "prod")))
    (is (empty? (config-reads calls)))))

(deftest a-dsl-detective-reads-the-pinned-context
  (let [spec (dsl/compile-detective
                        {:gumshoe/dsl :v0-experimental
                         :kind :detective
                         :description "Nodes that are cordoned"
                         :prerequisites {}
                         :reads {:nodes [:list "nodes" {:namespace :cluster}]}
                         :checks [{:name "cordoned" :description "cordoned" :severity :info :each :nodes
                                   :expect [:not [:field [:spec :unschedulable] := true]]
                                   :says "cordoned"}]})
        {:keys [calls]} (recorded #(binding [kube-context/*pinned* prod] ((:collect spec) {})))]
    (is (seq (cluster-calls calls)))
    (is (empty? (stray-contexts (cluster-calls calls) "prod")))))

;; --- a whole book in a fresh bb ----------------------------------------------------

(defn- absolute-classpath
  []
  (->> (str/split (System/getProperty "java.class.path") #":")
       (map #(str (fs/absolutize %)))
       (str/join ":")))

(def ^:private fake-kubectl
  "A kubectl holding the contexts laptop (current) and prod, logging every call."
  (str "#!/bin/sh\n"
       "echo \"$*\" >> \"$FAKE_DIR/kubectl.log\"\n"
       "case \"$*\" in\n"
       "  *\"config view\"*) cat \"$FAKE_DIR/kubeconfig.json\" ;;\n"
       "  *\"auth can-i\"*) echo yes ;;\n"
       "  *api-resources*) printf 'nodes  no  v1  false  Node\\n' ;;\n"
       "  *\" get \"*) printf '{\"kind\":\"List\",\"items\":[]}' ;;\n"
       "  *version*) echo '{\"clientVersion\":{\"gitVersion\":\"v1.31.0\"}}' ;;\n"
       "  *) echo '{}' ;;\n"
       "esac\n"))

(defn- run-book
  "Runs a detective book with --context in a fresh bb from dir, against the
   fake kubectl, and returns {:exit :out :err :kubectl}."
  [dir & args]
  (fs/create-dirs (fs/path dir "bin"))
  (spit (str (fs/path dir "bin" "kubectl")) fake-kubectl)
  (fs/set-posix-file-permissions (fs/path dir "bin" "kubectl") "rwxr-xr-x")
  (spit (str (fs/path dir "kubeconfig.json")) (json/write-string kubeconfig))
  (fs/delete-if-exists (fs/path dir "kubectl.log"))
  (let [script (str "(require '[gumshoe.detective :as detective])"
                    "(binding [*command-line-args* " (pr-str (vec args)) "]"
                    "  (detective/book {:description \"names its cluster\""
                    "                   :options {:context {:desc \"the kube context\"}}"
                    "                   :kube-context (fn [opts] (:context opts))"
                    "                   :prerequisites {:kubectl-can-get [\"nodes\"] :cluster-capabilities []}"
                    "                   :detectives [{:name \"cluster\" :description \"names the cluster\" :requires [\"nodes\"]"
                    "                                 :detect (fn [e] [{:severity :info :component \"c\""
                    "                                                   :summary (str \"cluster=\" (get e \"cluster\"))}])}]}))")
        result @(process/process {:dir (str dir) :out :string :err :string :in "" :continue true
                                  :extra-env {"GUMSHOE_ENV" (str (fs/path dir "env.edn"))
                                              "NO_COLOR" "1"
                                              "KUBECONFIG" "/dev/null"
                                              "FAKE_DIR" (str dir)
                                              "PATH" (str (fs/path dir "bin") ":" (System/getenv "PATH"))}}
                                 "bb" "-cp" (absolute-classpath) "-e" script)
        log (fs/path dir "kubectl.log")]
    (assoc (select-keys result [:exit :out :err])
           :kubectl (if (fs/exists? log) (str/split-lines (slurp (str log))) []))))

(defn- logged-context-calls
  "The logged kubectl calls that talk to a cluster."
  [lines]
  (remove #(str/starts-with? % "config view") lines))

(deftest a-fresh-book-run-names-the-pinned-context-everywhere
  (fs/with-temp-dir [dir {}]
    (let [{:keys [exit out err kubectl]} (run-book dir "--context" "prod" "--output" "json")
          output (str out err)
          talks (logged-context-calls kubectl)]
      (is (= 0 exit) output)
      (testing "the prerequisite banner names the pinned cluster"
        (is (str/includes? output "Kubernetes cluster: kube.prod.example") output)
        (is (not (str/includes? output "kind-laptop")) output))
      (testing "the report names the pinned cluster"
        (is (str/includes? out "cluster=kube.prod.example") out))
      (testing "every call that talks to a cluster names the pinned context"
        (is (some #(str/includes? % " get nodes") talks) (pr-str kubectl))
        (is (seq talks))
        (is (every? #(str/starts-with? % "--context=prod ") talks) (pr-str talks)))
      (testing "the kubeconfig is read once"
        (is (= ["config view --output json"] (filter #(str/starts-with? % "config view") kubectl)))))))

(deftest a-fresh-book-run-refuses-an-unknown-context-before-reading-anything
  (fs/with-temp-dir [dir {}]
    (let [{:keys [exit out err kubectl]} (run-book dir "--context" "nope" "--output" "json")
          output (str out err)]
      (is (= 1 exit) output)
      (is (str/includes? output "the kubeconfig has no kube context named nope") output)
      (is (str/includes? output "UNKNOWN KUBE CONTEXT - nothing was attempted") output)
      (is (not (str/includes? output "Prerequisites")) "no prerequisite is checked")
      (is (empty? (logged-context-calls kubectl)) (pr-str kubectl)))))

(deftest a-fresh-book-run-without-context-reads-the-current-one
  (fs/with-temp-dir [dir {}]
    (let [{:keys [exit out err kubectl]} (run-book dir "--output" "json")
          output (str out err)
          talks (logged-context-calls kubectl)]
      (is (= 0 exit) output)
      (is (str/includes? output "Kubernetes cluster: kind-laptop") output)
      (is (str/includes? out "cluster=kind-laptop") out)
      (is (every? #(str/starts-with? % "--context=laptop ") talks) (pr-str talks)))))
