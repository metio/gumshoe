;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns gumshoe.main
  "The front doors, as functions. The repo-root scripts (./gumshoe, ./detect,
   ./run, ./investigate) are thin wrappers over these, and a casebook that has
   gumshoe as a dependency exposes the same doors through bb.edn :tasks:

     :tasks {gumshoe {:requires ([gumshoe.main :as main])
                      :task (System/exit (main/front-door *command-line-args*))}
             run     {:requires ([gumshoe.main :as main])
                      :task (System/exit (main/run *command-line-args*))}}

   Every book is named by its path relative to its checkout
   (runbooks/detectives/fabric.clj) and resolved through the catalog, so a door
   launches the same book whether it lives under the working directory (the
   monorepo, or a casebook's own book, which wins) or under ~/.gitlibs (a
   casebook's dependency). `--list` prints that path, and either door runs it:
   `bb run <path> [flags]` or `bb gumshoe <path> [flags]`. Each
   function returns an exit code; the caller decides whether to System/exit.
   A task wired with (exec 'gumshoe.main/run) still receives the raw flags, but
   babashka drops the returned exit code, so a casebook passes it to System/exit."
  (:require [clojure.string :as str]
            [gumshoe.catalog :as catalog]
            [gumshoe.flags :as flags]
            [gumshoe.fuzzy-finder :as fuzzy]
            [gumshoe.interact :as interact]
            [gumshoe.shell :as shell]
            [gumshoe.stdout :as stdout]))

(defn- raw-args
  "The raw command-line arguments. babashka's exec hands a task function the
   flags it parsed itself as a map, while every door parses them with its own
   spec, so a map stands for *command-line-args*."
  [args]
  (if (map? args) (vec *command-line-args*) args))

(defn book-command
  "The command that runs the book file at path with the flags extra: `bb
   <file>` for a Clojure book, and for an EDN book the gumshoe.edn-book
   runner, which reads and compiles the file and evaluates nothing in it."
  [path extra]
  (into (if (catalog/edn-book? path)
          ["bb" "-m" "gumshoe.edn-book" (str path)]
          ["bb" (str path)])
        extra))

(defn- launch-book
  "Runs the book at path with the extra flags in the foreground and returns
   its exit code."
  [path extra]
  (apply shell/run-with-output (book-command path extra)))

(defn- launch
  "Runs a book by its catalog-resolved path, forwarding extra flags."
  [suffix & extra]
  (launch-book (catalog/resolve-path suffix) extra))

(defn- book-path?
  "Whether a first argument names a book file rather than search terms."
  [arg]
  (and (string? arg) (or (str/ends-with? arg ".clj") (catalog/edn-book? arg))))

(defn- launch-path
  "Runs the book a listed or local path names, forwarding the flags after it, or
   reports the near matches and returns 1 when the path names no book."
  [path extra]
  (let [{book :path :keys [error near]} (catalog/resolve-book path (catalog/books) (catalog/casebook-root))]
    (if book
      (launch-book book extra)
      (do (stdout/error error)
          (when (seq near)
            (stdout/err-println "did you mean:")
            (run! #(stdout/err-println (str "  " %)) near))
          (stdout/err-println "list every book with --list")
          1))))

(defn- books-under
  "Every catalog book whose path sits under a book-root dir (playbooks, firebooks)
   - matched on the path segment so it works for absolute gitlibs paths too."
  [root]
  (filter #(str/includes? (:path %) (str "/" root "/")) (catalog/books)))

(defn- display
  "How the book finder lists a book: its description and name, or its name
   alone."
  [{:keys [name description]}]
  (if description (format "%s  —  %s" description name) name))

(def ^:private back-item "⬅ Back")

(defn- menu-choice
  "Selects one label from a guided menu. With `back?`, a '⬅ Back' row is offered
   and both choosing it and pressing ESC resolve to :back, so a submenu returns to
   the level above instead of exiting the whole flow. At the top level (`back?`
   false) ESC resolves to nil, which the caller treats as quit. An optional query
   prefills the fuzzy filter, so search terms still seed a launch."
  ([prompt labels back?] (menu-choice prompt labels back? nil))
  ([prompt labels back? query]
   (let [choice (fuzzy/select-single prompt (cond-> (vec labels) back? (conj back-item)) query)]
     (cond
       (= choice back-item) :back
       (and back? (nil? choice)) :back
       :else choice))))

;; ---------------------------------------------------------------------------
;; ./investigate - drill down from a lead

(defn investigate
  "Follows the thread from a symptom to a cause. All flags pass through to the
   investigate book (--host/--pod/--node/--namespace, or bare to be asked)."
  [args]
  (apply launch "runbooks/investigate.clj" (raw-args args)))

;; ---------------------------------------------------------------------------
;; ./run - fuzzy-launch any single book

(def ^:private run-spec
  {:spec {:dry-run {:desc "Pass --dry-run through to the chosen book" :coerce :boolean}
          :list {:desc "Print every book as path, tab, description instead of asking" :coerce :boolean}
          :no-color {:desc "Disable colored output (also honors NO_COLOR)" :coerce :boolean}
          :help {:desc "Show this help message" :alias :h :coerce :boolean}}
   :restrict true
   :error-fn (fn [{:keys [msg]}]
               (stdout/error msg)
               (stdout/err-println "run with --help to see the available flags")
               (System/exit 1))})

(defn catalog-lines
  "One line per book, its stable path and its description separated by a tab,
   so a script or an agent without a terminal can find the book it needs and run
   it with `bb run <path>` or `bb gumshoe <path>`. The path is the book's :id,
   the same for every gumshoe pin; a book without one prints its file path. A
   book without a literal description keeps an empty second column."
  [books]
  (map (fn [{:keys [id path description]}] (str (or id path) "\t" (or description ""))) books))

(defn- passthrough
  "The door flags in opts a launched book receives: --dry-run and
   --no-color."
  [opts]
  (cond-> []
    (:dry-run opts) (conj "--dry-run")
    (:no-color opts) (conj "--no-color")))

(defn run
  "Launches any single book by fuzzy search. Search terms prefill the filter.
   `back?` (set when reached from the guided menu) offers a Back row and returns
   :back so the caller can step up a level."
  ([args] (run args false))
  ([args back?]
   (stdout/with-run-terminal
     (let [raw (raw-args args)
           {:keys [opts args]} (when-not (book-path? (first raw)) (flags/parse-with-search-terms raw run-spec "run"))]
       (when (:no-color opts) (stdout/disable-colors!))
       (cond
         (book-path? (first raw))
         (launch-path (first raw) (rest raw))
  
         (:help opts)
         (do (stdout/err-println (stdout/bold "run - launch any single book by fuzzy search"))
             (stdout/err-println "  [--dry-run] [--no-color] [search terms]  (an option after a search term is refused)")
             (stdout/err-println "  <path> [flags]  run the book at a listed path, e.g. runbooks/detectives/fabric.clj")
             (stdout/err-println "  --list  print every book as path, tab, description")
             0)
  
         (:list opts)
         (do (run! println (catalog-lines (catalog/books)))
             0)
  
         :else
         (let [books (catalog/books)
               choice (menu-choice "Which book?" (mapv display books) back? (str/join " " args))]
           (cond
             (= :back choice) :back
             :else
             (let [book (first (filter #(= choice (display %)) books))]
               (if (nil? book)
                 (do (stdout/error "nothing selected - try again when you know the book you want") 1)
                 (launch-book (:path book) (passthrough opts)))))))))))

;; ---------------------------------------------------------------------------
;; ./detect - guided "what hurts?" scan of an area

(def investigations
  [{:label "🔦 Drill down - follow the thread from a hostname, namespace, node, or pod"
    :book "runbooks/investigate.clj"}
   {:label "🌍 Everything - the full cluster investigation"
    :book "runbooks/detectives/cluster.clj"}
   {:label "🧨 Workloads - crash loops, missing replicas, failed jobs, storage"
    :book "runbooks/detectives/workloads.clj"}
   {:label "🧱 Platform - nodes, calico network, CSI storage layer"
    :book "runbooks/detectives/platform.clj"}
   {:label "⏫ Upgrade readiness - removed APIs, webhooks, version skew, drain blockers"
    :book "runbooks/detectives/upgrade.clj"}
   {:label "🔐 Security - RBAC, pod security, network policies"
    :book "runbooks/detectives/security.clj"}
   {:label "🧭 Posture - probes, image tags, replicas, disruption budgets, deprecated APIs"
    :book "runbooks/detectives/posture.clj"}
   {:label "🌐 DNS - nameservers, replication, dual stack"
    :book "runbooks/detectives/dns.clj"}
   {:label "🕸️  Fabric - EVPN-VXLAN MAC ownership across the hypervisors"
    :book "runbooks/detectives/fabric.clj"}
   {:label "📡 external-dns - do all declared hostnames resolve?"
    :book "tools/external-dns/runbooks/scan.clj"}
   {:label "🔀 Traffic - Gateway API gateways and routes"
    :book "tools/gateway/runbooks/scan.clj"}
   {:label "📧 Mail - deliverability (SPF/DKIM/DMARC/rDNS) and SMTP/POP3/IMAP services"
    :book "runbooks/detectives/mail.clj"}
   {:label "🔏 TLS chains - CA keys on P-256 (Chrome 2027-03-15), post-quantum key exchange, expiry"
    :book "runbooks/detectives/tls_chain.clj"}
   {:label "📤 Upload limits - the nginx + php-fpm chain for a Moodle/Nextcloud app"
    :book "tools/upload/runbooks/scan.clj"}
   {:label "🐘 Databases - CloudNativePG and db-operator"
    :book "runbooks/detectives/databases.clj"}
   {:label "🏗️  Cluster API - workload Clusters, Machines and health checks"
    :book "tools/cluster-api/runbooks/scan.clj"}
   {:label "🧩 Crossplane - Providers, Functions and Configurations"
    :book "tools/crossplane/runbooks/scan.clj"}
   {:label "🚦 Traefik - IngressRoutes and Middlewares whose references do not resolve"
    :book "tools/traefik/runbooks/scan.clj"}
   {:label "🪂 Karpenter - NodePools and NodeClaims"
    :book "tools/karpenter/runbooks/scan.clj"}
   {:label "📨 Messaging - Strimzi Kafka clusters, connectors, topics and users"
    :book "tools/strimzi/runbooks/scan.clj"}
   {:label "🧮 Batch - Kueue queues and Workloads"
    :book "tools/kueue/runbooks/scan.clj"}
   {:label "💾 Backups - Velero storage, schedules, backups and restores"
    :book "tools/velero/runbooks/scan.clj"}
   {:label "🔒 TLS - cert-manager certificates and ACME orders"
    :book "tools/certmanager/runbooks/scan.clj"}
   {:label "🔁 GitOps - flux sources and reconciliations"
    :book "tools/flux/runbooks/gitops.clj"}
   {:label "🐙 Argo CD - Applications, syncs and ApplicationSets"
    :book "tools/argocd/runbooks/scan.clj"}
   {:label "🐤 Canaries - Flagger progressive delivery"
    :book "tools/flagger/runbooks/scan.clj"}
   {:label "🎬 Delivery - StageSet staged rollouts"
    :book "tools/stageset/runbooks/scan.clj"}
   {:label "📐 Rendering - JaaS Jsonnet snippets and the artifacts they publish"
    :book "tools/jaas/runbooks/scan.clj"}
   {:label "📈 Observability - the prometheus-operator stack"
    :book "tools/prometheus/runbooks/scan.clj"}
   {:label "⚡ Events - Warning events from the last hour"
    :book "runbooks/detectives/events.clj"}
   {:label "📊 Thanos - the query layer: readiness, stores, rules (port-forward)"
    :book "tools/thanos/runbooks/scan.clj"}
   {:label "📜 Loki - readiness and component ring health (port-forward)"
    :book "tools/loki/runbooks/scan.clj"}
   {:label "💬 Matrix - client/federation APIs, signing keys, delegation"
    :book "tools/matrix/runbooks/scan.clj"}
   {:label "💾 Restic - are backups actually landing? (asks for repositories)"
    :book "tools/restic/runbooks/scan.clj" :needs-repositories? true}
   {:label "🐙 Ceph - the storage cluster itself (asks for a host)"
    :book "tools/ceph/runbooks/scan.clj" :needs-host? true}
   {:label "🌌 OpenNebula - hosts, VMs, datastores (asks for the frontend)"
    :book "tools/opennebula/runbooks/scan.clj" :needs-frontend? true}])

(defn- detect-refusal!
  "Reports the refused detect flags of a babashka.cli error and exits 1."
  [{:keys [msg]}]
  (stdout/error msg)
  (stdout/err-println "run with --help to see the available flags")
  (System/exit 1))

(def ^:private detect-spec
  {:spec {:dry-run {:desc "Pass --dry-run through to the chosen book" :coerce :boolean}
          :no-color {:desc "Disable colored output (also honors NO_COLOR)" :coerce :boolean}
          :help {:desc "Show this help message" :alias :h :coerce :boolean}}
   :restrict true
   :error-fn #'detect-refusal!})

(defn detect-options
  "The options ./detect makes of its arguments. A positional argument is
   refused (flags/parse-without-positionals), so a --dry-run after a stray
   word is never dropped while the chosen book runs for real."
  [args]
  (flags/parse-without-positionals args detect-spec "./detect"))

(defn- ask
  "Asks question at the terminal and returns the trimmed line typed, or nil
   for an empty one, the end of input or nobody at a terminal."
  [question]
  (interact/ask-line (str/trimr question)))

(defn detect
  "Starts an investigation when something hurts: pick an area, launch its scan.
   `back?` (set when reached from the guided menu) offers a Back row and returns
   :back so the caller can step up a level."
  ([args] (detect args false))
  ([args back?]
   (stdout/with-run-terminal
     (let [opts (detect-options (raw-args args))]
       (when (:no-color opts) (stdout/disable-colors!))
       (if (:help opts)
         (do (stdout/err-println (stdout/bold "detect - start an investigation when something hurts"))
             (doseq [{:keys [label]} investigations] (stdout/err-println (str "  " label)))
             0)
         (let [extra (passthrough opts)
               choice (menu-choice "What hurts?" (mapv :label investigations) back?)]
           (if (= :back choice)
             :back
             (let [{:keys [book needs-host? needs-frontend? needs-repositories?]}
                   (first (filter #(= choice (:label %)) investigations))]
               (cond
                 (nil? book)
                 (do (stdout/error "nothing selected - run again when it hurts") 1)
  
                 needs-host?
                 (if-let [host (ask "Which ceph host should I SSH into? ")]
                   (apply launch book "--host" host extra)
                   (do (stdout/error "no host given") 1))
  
                 needs-frontend?
                 (if-let [frontend (ask "Which OpenNebula frontend should I SSH into? (empty: the one in env.edn) ")]
                   (apply launch book "--frontend" frontend extra)
                   (apply launch book extra))
  
                 needs-repositories?
                 (if-let [repository (ask "Which restic repository should I check? (empty: the one in env.edn) ")]
                   (apply launch book "--repository" repository extra)
                   (apply launch book extra))
  
                 :else
                 (apply launch book extra))))))))))

;; ---------------------------------------------------------------------------
;; ./gumshoe - the one front door

(def ^:private gumshoe-spec
  {:spec {:dry-run (get-in run-spec [:spec :dry-run])
          :no-color (get-in run-spec [:spec :no-color])
          :host {:desc "Drill down from a hostname a user reported" :coerce :string}
          :pod {:desc "Drill down from a pod (namespace/name)" :coerce :string}
          :node {:desc "Drill down from a node" :coerce :string}
          :namespace {:desc "Drill down from a namespace" :alias :n :coerce :string}
          :list {:desc "Print every book as path, tab, description instead of asking" :coerce :boolean}
          :help {:desc "Show this help message" :alias :h :coerce :boolean}}
   :restrict true
   :error-fn (fn [{:keys [msg]}]
               (stdout/error msg)
               (stdout/err-println "run --help for the shortcuts, or with no arguments for the guided menu")
               (System/exit 1))})

(defn- lead-args
  "The lead flags in opts as the drill-down takes them: --host, --pod,
   --node and --namespace."
  [opts]
  (cond-> []
    (:host opts) (conj "--host" (:host opts))
    (:pod opts) (conj "--pod" (:pod opts))
    (:node opts) (conj "--node" (:node opts))
    (:namespace opts) (conj "--namespace" (:namespace opts))))

(def ^:private follow-lead "🔦 Follow a lead - a hostname, pod, node, or namespace you suspect")
(def ^:private scan-area "🩺 Scan for symptoms - what hurts, across an area of the cluster")
(def ^:private run-book "📖 Run a book - a single action, you already know which")
(def ^:private run-playbook "📋 Run a playbook - a multi-step procedure, start to finish")
(def ^:private fire-drill "🔥 Practice a fire drill - break something on purpose to train the team")

(defn- pick-and-run
  "Picks and launches one book under a root (playbooks/firebooks). `back?` (set
   when reached from the guided menu) offers a Back row and returns :back."
  ([prompt root] (pick-and-run prompt root false))
  ([prompt root back?]
   (let [books (books-under root)]
     (if (empty? books)
       (do (stdout/error (format "no %s found" root)) 1)
       (let [choice (menu-choice prompt (mapv display books) back?)]
         (if (= :back choice)
           :back
           (let [book (first (filter #(= choice (display %)) books))]
             (if book (launch-book (:path book) []) 1))))))))

(defn- guided
  "The guided menu: asks what the operator is doing and opens that path,
   showing the menu again when a submenu returns :back. Returns the exit
   code of what ran, or 1 when the operator quits."
  []
  ;; The top menu loops: a submenu that returns :back (its Back row or ESC) re-
  ;; shows this menu instead of exiting, so a wrong turn costs one keypress. ESC
  ;; here, at the top, quits. condp/= compares against the def'd label strings;
  ;; `case` would match the literal symbols (it does not evaluate its test
  ;; constants) and never hit, throwing "No matching clause" on every selection.
  (loop []
    (let [result (condp = (menu-choice "what are you doing?"
                                       [follow-lead scan-area run-book run-playbook fire-drill]
                                       false)
                   nil 1
                   follow-lead (investigate [])
                   scan-area (detect [] true)
                   run-book (run [] true)
                   run-playbook (pick-and-run "which playbook?" "playbooks" true)
                   fire-drill (pick-and-run "which fire drill?" "firebooks" true))]
      (if (= :back result) (recur) result))))

(defn front-door
  "The guided menu, a lead shortcut, or a fuzzy book search - the one door."
  [args]
  (stdout/with-run-terminal
    (let [raw (raw-args args)
          {:keys [opts args]} (when-not (book-path? (first raw)) (flags/parse-with-search-terms raw gumshoe-spec "gumshoe"))]
      (when (:no-color opts) (stdout/disable-colors!))
      (cond
        (book-path? (first raw)) (launch-path (first raw) (rest raw))
        (:help opts)
        (do (stdout/err-println (stdout/bold "gumshoe - the SRE detective"))
            (stdout/err-println "  gumshoe                     the guided menu")
            (stdout/err-println "  gumshoe --host <hostname>   drill down from a lead (also --pod/--node/--namespace)")
            (stdout/err-println "  gumshoe [--dry-run] [--no-color] <search terms>")
            (stdout/err-println "                              fuzzy-launch a book by name (an option after a search term is refused)")
            (stdout/err-println "  gumshoe <path> [flags]      run the book at a listed path")
            (stdout/err-println "  gumshoe --list              print every book as path, tab, description")
            0)
        (:list opts) (do (run! println (catalog-lines (catalog/books))) 0)
        (some opts [:host :pod :node :namespace]) (investigate (into (lead-args opts) (passthrough opts)))
        ;; A dry run rehearses one book, so --dry-run without search terms opens
        ;; the book finder rather than the guided menu, whose scans change nothing.
        (or (seq args) (:dry-run opts)) (run (into (passthrough opts) args))
        :else (guided)))))
