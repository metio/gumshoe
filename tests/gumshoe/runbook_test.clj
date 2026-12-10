;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns gumshoe.runbook-test
  (:require [babashka.fs :as fs]
            [babashka.process :as process]
            [briko.process.fake :as fake]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [gumshoe.command :as command]
            [gumshoe.config :as config]
            [gumshoe.flags :as flags]
            [gumshoe.kubectl :as kubectl]
            [gumshoe.ping :as ping]
            [gumshoe.prerequisites :as prerequisites]
            [gumshoe.runbook :as runbook]
            [gumshoe.shell :as shell]))

;; The prerequisites registry is a process-wide atom; reset it around each test.
(use-fixtures :each (fn [t]
                      (reset! @#'prerequisites/checks {})
                      (t)
                      (reset! @#'prerequisites/checks {})))

(def ^:private unknown-items #'runbook/unknown-prerequisite-items)
(def ^:private book-heading #'runbook/book-heading)
(def ^:private can-i-item #'runbook/can-i-item)

(deftest book-heading-test
  (testing "the kind comes from the book's path segment, not a fixed 'Runbook'"
    (is (= "📋 Playbook · node maintenance"
           (book-heading "/x/playbooks/kubernetes/node_maintenance.clj" "node maintenance")))
    (is (= "🔥 Firebook · simulate an ImagePullBackOff"
           (book-heading "/x/firebooks/kubernetes/image_pull.clj" "simulate an ImagePullBackOff")))
    (is (= "🚀 Runbook · cordon a node"
           (book-heading "/x/runbooks/kubernetes/nodes/cordon.clj" "cordon a node")))
    (is (= "📋 Playbook · ceph upgrade"
           (book-heading "/x/tools/ceph/playbooks/upgrade.clj" "ceph upgrade"))
        "a tool package's playbook is still a Playbook"))
  (testing "a blank or missing description leaves just the kind; a missing path is a runbook"
    (is (= "🔥 Firebook" (book-heading "/x/firebooks/a.clj" nil)))
    (is (= "🚀 Runbook" (book-heading nil "")))))
(def ^:private cluster-item #'runbook/cluster-item)

(defn- run-thunk [[_heading thunk]] (thunk))

(deftest kubectl-permission-label-test
  (testing "a resource the cluster knows renders as its Kind, verb upper-cased and Kubernetes-scoped"
    (with-redefs [kubectl/resource-kind {"pods" "Pod"}
                  kubectl/can-i? (constantly true)]
      (let [[heading _] (can-i-item "get" "pods")]
        (is (= "Kubernetes: can GET Pod resources" heading))
        (is (= {:ok? true :label "Kubernetes: can GET Pod resources"}
               (run-thunk (can-i-item "get" "pods"))))))
    (with-redefs [kubectl/resource-kind {"nodes" "Node"}
                  kubectl/can-i? (constantly false)]
      (is (= {:ok? false :label "Kubernetes: cannot PATCH Node resources"}
             (run-thunk (can-i-item "patch" "nodes"))))))
  (testing "an unknown or unreachable resource falls back to the verbatim name, never a fabricated Kind"
    (with-redefs [kubectl/resource-kind (constantly nil)
                  kubectl/can-i? (constantly true)]
      (is (= "Kubernetes: can GET helmreleases.helm.toolkit.fluxcd.io"
             (first (can-i-item "get" "helmreleases.helm.toolkit.fluxcd.io")))))))

(deftest cluster-label-test
  (testing "no context: names Kubernetes explicitly"
    (with-redefs [kubectl/current-cluster (constantly "")]
      (is (= {:ok? false :label "not connected to any Kubernetes cluster"}
             (run-thunk (cluster-item []))))))
  (testing "a suitable cluster: 'Kubernetes cluster: <name>'"
    (with-redefs [kubectl/current-cluster (constantly "kube.example.org")
                  config/known-clusters (constantly [])
                  config/env-value (constantly nil)]
      (is (= "connected to a suitable Kubernetes cluster" (first (cluster-item []))))
      (is (= {:ok? true :label "Kubernetes cluster: kube.example.org"}
             (run-thunk (cluster-item [])))))))

(deftest unknown-prerequisite-fails-closed-test
  (testing "a built-in prerequisite key is not flagged as unknown"
    (is (empty? (unknown-items {:installed-tools ["kubectl"]
                                :kubectl-can-get ["pods"]
                                :can-ping-using-ipv4 [:host]
                                :existing-paths [:checkout {:option :out :writable true}]}))))
  (testing "a plugin-registered key is not flagged as unknown"
    (prerequisites/register-check! :change-window (fn [_ _] []))
    (is (empty? (unknown-items {:change-window "prod"}))))
  (testing "a declared key nothing handles becomes a fail-closed checklist item"
    (let [items (unknown-items {:no-such-prerequisite "x"})]
      (is (= 1 (count items)) "no built-in or plugin handles this key, so it is unknown")
      (is (false? (:ok? ((second (first items)))))
          "the unknown key blocks the book instead of being silently dropped"))))

(def ^:private prerequisite-items #'runbook/prerequisite-items)
(def ^:private ping-item #'runbook/ping-item)

(defn- headings [prerequisites opts]
  (mapv first (prerequisite-items prerequisites opts)))

(deftest a-host-to-ping-requires-the-ping-tool
  (testing "a non-blank IPv4 host lists ping among the required tools"
    (is (some #{"tool: ping"} (headings {:can-ping-using-ipv4 [:host]} {:host "a.example.org"}))))
  (testing "a non-blank IPv6 host lists ping among the required tools"
    (is (some #{"tool: ping"} (headings {:can-ping-using-ipv6 [:host]} {:host "a.example.org"}))))
  (testing "both declarations list ping once, beside the book's own tools"
    (let [hs (headings {:installed-tools ["dig"] :can-ping-using-ipv4 [:v4] :can-ping-using-ipv6 [:v6]}
                       {:v4 "a.example.org" :v6 "b.example.org"})]
      (is (= 1 (count (filter #{"tool: ping"} hs))))
      (is (some #{"tool: dig"} hs))))
  (testing "a book that lists ping itself keeps one ping row"
    (is (= 1 (count (filter #{"tool: ping"}
                            (headings {:installed-tools ["ping"] :can-ping-using-ipv4 [:host]}
                                      {:host "a.example.org"}))))))
  (testing "a blank or absent host requires no ping"
    (is (not-any? #{"tool: ping"} (headings {:can-ping-using-ipv4 [:host]} {:host ""})))
    (is (not-any? #{"tool: ping"} (headings {:can-ping-using-ipv6 [:host]} {:host "  "})))
    (is (not-any? #{"tool: ping"} (headings {:can-ping-using-ipv4 [:host] :can-ping-using-ipv6 [:other]} {}))))
  (testing "a book declaring neither requires no ping"
    (is (not-any? #{"tool: ping"} (headings {:installed-tools ["dig"]} {:host "a.example.org"})))
    (is (not-any? #{"tool: ping"} (headings {} {})))))

(deftest a-missing-ping-fails-as-a-missing-tool-not-an-unreachable-host
  (with-redefs [command/installed? (fn [tool] (not= "ping" tool))
                ping/reachable? (fn [& _] (throw (ex-info "ping must not run without ping" {})))]
    (let [results (map run-thunk (prerequisite-items {:can-ping-using-ipv4 [:host]} {:host "a.example.org"}))
          labels (set (map :label results))]
      (is (contains? labels "tool not installed: ping"))
      (is (contains? labels "not checked: a.example.org (IPv4), ping is not installed"))
      (is (not-any? #(str/starts-with? % "not reachable") labels))))
  (testing "with ping installed, the row reports what ping answered"
    (with-redefs [command/installed? (constantly true)
                  ping/reachable? (fn [version _] (= 6 version))]
      (is (= {:ok? true :label "reachable: b.example.org (IPv6)"} (run-thunk (ping-item 6 "b.example.org"))))
      (is (= {:ok? false :label "not reachable: b.example.org (IPv4)"} (run-thunk (ping-item 4 "b.example.org")))))))

(deftest a-book-loaded-for-checking-is-not-run
  (let [ran (atom false)
        config {:description "Would run" :action (fn [_ _] (reset! ran true) true)}]
    (is (= config (binding [runbook/*loading* true] (runbook/execute! config)))
        "execute! hands back the config it was given")
    (is (false? @ran))))

(defn- absolute-classpath
  "This run's classpath with every entry absolute, so a bb started in another
   directory loads the same libraries."
  []
  (->> (str/split (System/getProperty "java.class.path") #":")
       (map #(str (fs/absolutize %)))
       (str/join ":")))

(defn- run-book
  "Runs a book declaring an :existing-paths prerequisite in a fresh bb, from a
   scratch directory with no env.edn, with the given arguments."
  [dir & args]
  (let [script (str "(require '[gumshoe.runbook :as runbook])"
                    "(binding [*command-line-args* " (pr-str (vec args)) "]"
                    "  (runbook/execute! {:description \"needs a checkout\" :announce? false"
                    "                     :options {:checkout {:desc \"the checkout\"}}"
                    "                     :prerequisites {:existing-paths [:checkout]}"
                    "                     :action (fn [_ _] (println \"ACTION RAN\") true)}))")]
    @(process/process {:dir (str dir) :out :string :err :string :continue true
                       :extra-env {"GUMSHOE_ENV" (str (fs/path dir "env.edn")) "NO_COLOR" "1"}}
                      "bb" "-cp" (absolute-classpath) "-e" script)))

(defn- run-legacy-book
  "Runs a change book whose two steps are legacy :execute! thunks, with an
   :effect step between them, in a fresh bb from a scratch directory with
   no env.edn, with the given arguments. Each thunk prints when it runs."
  [dir & args]
  (let [script (str "(require '[gumshoe.runbook :as runbook] '[gumshoe.flow :as flow] '[gumshoe.effect :as effect])"
                    "(defn legacy [action] (flow/change! {:confirmation {:action action :target \"c\" :items [\"x\"]}"
                    "                                     :execute! (fn [] (println (str \"THUNK RAN \" action)) true)}))"
                    "(binding [*command-line-args* " (pr-str (vec args)) "]"
                    "  (runbook/execute! {:description \"upgrades\" :announce? false :change? true"
                    "                     :action (fn [_ _] (and (legacy \"ratchet\")"
                    "                                            (flow/change! {:confirmation {:action \"label\" :target \"c\" :items [\"x\"]}"
                    "                                                           :effect [(effect/kubectl \"c\" \"label\" \"x\" \"a=b\")]})"
                    "                                            (legacy \"start\")))}))")]
    @(process/process {:dir (str dir) :out :string :err :string :continue true
                       :extra-env {"GUMSHOE_ENV" (str (fs/path dir "env.edn")) "NO_COLOR" "1"}}
                      "bb" "-cp" (absolute-classpath) "-e" script)))

(deftest a-dry-run-past-a-legacy-step-fails-and-runs-nothing-test
  (fs/with-temp-dir [dir {}]
    (let [{:keys [exit out err]} (run-legacy-book dir "--dry-run")
          output (str out err)]
      (is (= 1 exit) output)
      (is (not (str/includes? output "THUNK RAN")) "no thunk runs under --dry-run")
      (is (str/includes? output "would run: kubectl label x a=b") "the steps after a legacy one are still shown")
      (is (str/includes? output "not rehearsed: ratchet, start") output)
      (is (not (str/includes? output "DONE")) output))))

(deftest a-missing-directory-stops-the-book-in-the-prerequisites-test
  (fs/with-temp-dir [dir {}]
    (let [missing (str (fs/path dir "nonexistent"))
          {:keys [exit out err]} (run-book dir "--checkout" missing)
          output (str out err)]
      (is (= 1 exit))
      (is (str/includes? output "Prerequisites"))
      (is (str/includes? output (str "directory --checkout: " missing " does not exist")) output)
      (is (str/includes? output "PREREQUISITES NOT MET"))
      (is (not (str/includes? output "ACTION RAN")) "the action never runs")
      (is (not (str/includes? output "unexpected error"))))))

(deftest an-existing-directory-lets-the-book-run-test
  (fs/with-temp-dir [dir {}]
    (let [{:keys [exit out err]} (run-book dir "--checkout" (str dir))]
      (is (zero? exit) (str out err))
      (is (str/includes? out "ACTION RAN")))))

(defn- run-named-book
  "Runs a book with a --name option in a fresh bb, from a scratch directory
   with no env.edn, with the given arguments."
  [dir & args]
  (let [script (str "(require '[gumshoe.runbook :as runbook])"
                    "(binding [*command-line-args* " (pr-str (vec args)) "]"
                    "  (runbook/execute! {:description \"names a release\" :announce? false"
                    "                     :options {:name {:desc \"the release\" :alias :N :coerce :string}}"
                    "                     :action (fn [opts _] (println (str \"NAME=\" (:name opts))) true)}))")]
    @(process/process {:dir (str dir) :out :string :err :string :continue true
                       :extra-env {"GUMSHOE_ENV" (str (fs/path dir "env.edn")) "NO_COLOR" "1"}}
                      "bb" "-cp" (absolute-classpath) "-e" script)))

(deftest a-deprecated-alias-runs-the-book-with-a-note-on-stderr-test
  (fs/with-temp-dir [dir {}]
    (let [{:keys [exit out err]} (run-named-book dir "-s" "web")]
      (is (zero? exit) (str out err))
      (is (str/includes? out "NAME=web") "the deprecated alias still reaches --name")
      (is (str/includes? err "-s is a deprecated alias of --name; use -N") err)
      (is (not (str/includes? out "deprecated")) "the note stays off stdout"))))

(deftest the-current-alias-runs-the-book-without-a-note-test
  (fs/with-temp-dir [dir {}]
    (let [{:keys [exit out err]} (run-named-book dir "-N" "web")]
      (is (zero? exit) (str out err))
      (is (str/includes? out "NAME=web"))
      (is (not (str/includes? (str out err) "deprecated"))))))

(deftest arguments-test
  (let [options {:name {:desc "the release" :alias :N :coerce :string}}]
    (testing "the current alias and the long flag parse without a note"
      (is (= {:opts {:name "web"} :notes []} (runbook/arguments options ["-N" "web"])))
      (is (= {:opts {:name "web"} :notes []} (runbook/arguments options ["--name" "web"]))))
    (testing "a deprecated alias parses to its option and names its successor"
      (is (= {:opts {:name "web"} :notes ["-r is a deprecated alias of --name; use -N"]}
             (runbook/arguments options ["-r" "web"]))))
    (testing "an option that claims a deprecated letter keeps it"
      (is (= {:opts {:name "web" :release "r1"} :notes []}
             (runbook/arguments (assoc options :release {:desc "r" :alias :r :coerce :string})
                                ["--name" "web" "-r" "r1"]))))
    (testing "a book without the option refuses the letter"
      (is (thrown-with-msg? Exception #"Unknown option: -s"
                            (runbook/arguments {:host {:desc "h" :coerce :string}} ["-s" "web"]))))))

(deftest a-positional-argument-is-refused-test
  (let [options {:node {:desc "the node" :coerce :string}}
        refused (fn [args]
                  (try (runbook/arguments options args) :accepted
                       (catch clojure.lang.ExceptionInfo e (ex-data e))))]
    (testing "a stray word, wherever it stands, is refused and names itself"
      (doseq [args [["--node" "n" "stray" "--dry-run"]
                    ["stray" "--node" "n"]
                    ["--node" "n" "--" "stray"]]]
        (let [data (refused args)]
          (is (= :unexpected-argument (:cause data)) (pr-str args))
          (is (= "stray" (:argument data)))
          (is (str/starts-with? (:msg data) "unexpected argument: \"stray\"")))))
    (testing "a value given to a boolean flag is a positional argument too"
      (let [data (refused ["--dry-run" "yes" "--node" "n"])]
        (is (= "yes" (:argument data)))
        (is (str/includes? (:msg data) "a boolean flag such as --dry-run takes no value"))))
    (testing "the forms a boolean flag does take still parse"
      (is (= {:opts {:node "n" :dry-run true} :notes []} (runbook/arguments options ["--node" "n" "--dry-run"])))
      (is (= {:opts {:dry-run false} :notes []} (runbook/arguments options ["--dry-run=false"]))))
    (testing "an error-fn sees the refusal, and one that returns still never gets the half-read options"
      (let [seen (atom nil)]
        (is (thrown? clojure.lang.ExceptionInfo
                     (runbook/arguments options ["--node" "n" "stray" "--dry-run"] #(reset! seen %))))
        (is (= :unexpected-argument (:cause @seen)))))))

(deftest parse-without-positionals-test
  (let [spec {:spec {:dry-run {:coerce :boolean}} :restrict true}]
    (is (= {:dry-run true} (flags/parse-without-positionals ["--dry-run"] spec "a door")))
    (is (= {} (flags/parse-without-positionals [] spec "a door")))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"unexpected argument: \"x\" - a door takes only options"
                          (flags/parse-without-positionals ["x"] spec "a door")))
    (testing "an unknown flag is still babashka.cli's own refusal"
      (is (thrown-with-msg? Exception #"Unknown option: --nope"
                            (flags/parse-without-positionals ["--nope"] spec "a door"))))))

(defn- run-node-book
  "Runs a book with a --node option in a fresh bb, from a scratch directory
   with no env.edn, with the given arguments; its action prints whether it
   rehearsed and writes the marker file under dir."
  [dir & args]
  (let [marker (str (fs/path dir "effect-ran"))
        script (str "(require '[gumshoe.runbook :as runbook] '[gumshoe.flow :as flow])"
                    "(binding [*command-line-args* " (pr-str (vec args)) "]"
                    "  (runbook/execute! {:description \"cordons a node\" :announce? false :change? true"
                    "                     :options {:node {:desc \"the node\" :coerce :string}}"
                    "                     :action (fn [_ _] (println (str \"DRY-RUN=\" flow/*dry-run*))"
                    "                                       (spit " (pr-str marker) " \"x\") true)}))")]
    (assoc @(process/process {:dir (str dir) :out :string :err :string :continue true
                              :extra-env {"GUMSHOE_ENV" (str (fs/path dir "env.edn")) "NO_COLOR" "1"}}
                             "bb" "-cp" (absolute-classpath) "-e" script)
           :effect-ran? (fs/exists? marker))))

(deftest a-stray-word-before-dry-run-never-reaches-an-effect-test
  (fs/with-temp-dir [dir {}]
    (let [{:keys [exit out err effect-ran?]} (run-node-book dir "--node" "n" "stray" "--dry-run")]
      (is (= 1 exit) (str out err))
      (is (str/includes? err "unexpected argument: \"stray\"") err)
      (is (not (str/includes? out "DRY-RUN=")) "the action never runs")
      (is (false? effect-ran?) "nothing was changed"))))

(deftest dry-run-without-a-stray-word-rehearses-test
  (fs/with-temp-dir [dir {}]
    (let [{:keys [exit out err]} (run-node-book dir "--node" "n" "--dry-run")]
      (is (zero? exit) (str out err))
      (is (str/includes? out "DRY-RUN=true")))))

(deftest the-share-offer-is-asked-only-of-a-text-run-on-a-console-test
  (is (true? (runbook/offers-share? {:output "text" :console? true})))
  (is (true? (runbook/offers-share? {:output nil :console? true})) "a book without --output reports text")
  (doseq [output ["json" "edn" "sarif"]]
    (is (false? (runbook/offers-share? {:output output :console? true})) output))
  (is (false? (runbook/offers-share? {:output "text" :console? false})) "a pipe, cron or CI never waits on fzf"))

(deftest help-lists-the-deprecated-aliases-test
  (let [text (runbook/help {:description "names a release"
                            :options {:name {:desc "The release" :alias :N :coerce :string}}})]
    (is (str/includes? text "-N, --name"))
    (is (str/includes? text "The release (deprecated alias: -r, -s)"))))

(deftest a-run-is-read-only-only-when-it-reached-no-change
  (testing "a read-only book whose run touched nothing may hand out its calls"
    (is (true? (runbook/read-only-run? false {:applied 0})))
    (is (true? (runbook/read-only-run? false {}))))
  (testing "a change book never does, even one that posts nothing"
    (is (false? (runbook/read-only-run? true {:applied 0}))))
  (testing "a run that applied, stopped at or ran a change never does"
    (is (false? (runbook/read-only-run? false {:applied 1})))
    (is (false? (runbook/read-only-run? false {:applied 0 :stopped "ssh h -- kubectl netshoot run"})))
    (is (false? (runbook/read-only-run? false {:applied 0 :thunk :ok})))))

(deftest a-mutation-book-is-a-change-even-without-an-announcement
  (doseq [path ["runbooks/kubernetes/netshoot/node.clj"
                "runbooks/kubernetes/netshoot/pod.clj"]]
    (testing path
      (let [config (binding [runbook/*loading* true] (load-file path))]
        (is (false? (:announce? config)) "the book posts nothing to the changelog")
        (is (true? (:change? config)) "pre-hooks still see a change")))))

(deftest change-book?-test
  (testing "a book that announces is a change book unless it says otherwise"
    (is (true? (runbook/change-book? {} {})))
    (is (false? (runbook/change-book? {:announce? false} {})))
    (is (true? (runbook/change-book? {:announce? false :change? true} {})))
    (is (false? (runbook/change-book? {:change? false} {}))))
  (testing "a :change? function is judged on the parsed options"
    (let [config {:announce? false :change? (fn [opts] (some? (:promote opts)))}]
      (is (false? (runbook/change-book? config {})))
      (is (true? (runbook/change-book? config {:promote "pg-2"})))))
  (testing "its answer is a boolean"
    (is (true? (runbook/change-book? {:change? (constantly "yes")} {})))
    (is (false? (runbook/change-book? {:change? (constantly nil)} {})))))

(defn- book-config [path]
  (binding [runbook/*loading* true] (load-file path)))

(deftest debug-pods-and-promotions-are-changes-test
  (testing "netshoot run starts a privileged pod, so pre-hooks see a change"
    (is (true? (runbook/change-book? (book-config "runbooks/kubernetes/netshoot/run.clj") {}))))
  (testing "the cnpg console is a change only when it promotes"
    (let [config (book-config "tools/cnpg/runbooks/cnpg_console.clj")]
      (is (false? (runbook/change-book? config {})))
      (is (true? (runbook/change-book? config {:promote "pg-2"}))))))

(deftest every-bespoke-book-that-changes-declares-it-test
  (let [files (->> (concat (fs/glob "runbooks" "**.clj") (fs/glob "firebooks" "**.clj")
                           (fs/glob "tools" "*/runbooks/**.clj"))
                   (map str)
                   (filter #(let [text (slurp %)]
                              (and (str/includes? text "(runbook/execute!")
                                   (str/includes? text "flow/change!"))))
                   sort)]
    (is (seq files) "the sweep finds the bespoke books that call flow/change!")
    (doseq [path files]
      (let [config (book-config path)]
        (is (or (not (false? (:announce? config))) (contains? config :change?))
            (str path " changes something through flow/change! but posts nothing and declares no :change?, so pre-hooks would see a read-only book"))))))

;; --- git provenance ---------------------------------------------------------

(defn- git-answering
  "A runner answering git status, symbolic-ref and log with the given
   responses, by subcommand."
  [{:keys [status symbolic-ref log]}]
  (let [has? (fn [word] (fn [argv] (some #{word} argv)))]
    (fake/runner (vec (for [[word response] [["status" status] ["symbolic-ref" symbolic-ref] ["log" log]]
                            :when response]
                        [(has? word) response])))))

(def ^:private git-commit #'runbook/git-commit)
(def ^:private git-branch #'runbook/git-branch)

(deftest the-provenance-names-the-commit-and-the-branch
  (shell/with-runner (git-answering {:status {:exit 0 :out ""}
                                     :symbolic-ref {:exit 0 :out "refs/heads/release/1\n"}
                                     :log {:exit 0 :out "abc1234\n"}})
    (is (= "abc1234" (git-commit)))
    (is (= "release/1" (git-branch)))))

(deftest an-untracked-file-makes-the-tree-dirty
  (let [runner (git-answering {:status {:exit 0 :out "?? new.txt\u0000"}})]
    (shell/with-runner runner
      (is (= "DIRTY" (git-commit))))
    (is (some #(= "--untracked-files=normal" %) (:argv (first (fake/calls runner))))
        "untracked files count as git status --porcelain counts them")))

(deftest a-detached-head-is-named-head
  (shell/with-runner (git-answering {:symbolic-ref {:exit 1 :out ""}})
    (is (= "HEAD" (git-branch)))))

(deftest outside-a-repository-the-provenance-is-empty
  (shell/with-runner (git-answering {:status {:exit 128 :err "fatal: not a git repository"}
                                     :symbolic-ref {:exit 128 :err "fatal: not a git repository"}})
    (is (= "" (git-commit)))
    (is (= "" (git-branch)))))
