;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns gumshoe.investigation
  "The interactive drill-down engine. You focus on one subject, the engine shows
   its state, auto-surfaces the smoking gun for what looks wrong, and offers the
   related objects to pivot to and the live probes to run. Selecting a related
   object pivots focus and pushes a breadcrumb; selecting a probe runs it and
   stays. The loop continues until you end it, and the whole path - plus the
   exact commands, via the reproducer - is yours to keep.

   The point is to save clicks, not add them: for a crash-looping pod it already
   shows the crash logs; for a pending pod, the scheduling events; and the most
   likely next step leads the menu, marked. The pure decisions (which probe a
   situation calls for, how the menu is ordered, whether a hostname matches) live
   in testable helpers; only the fetching, the fzf prompt, and the loop are
   impure."
  (:require [briko.text :as text]
            [babashka.fs :as fs]
            [briko.edn :as edn]
            [briko.fs :as bfs]
            [clojure.string :as str]
            [gumshoe.command :as command]
            [gumshoe.fuzzy-finder :as fuzzy]
            [gumshoe.kubectl :as kubectl]
            [gumshoe.shell :as shell]
            [gumshoe.stdout :as stdout]
            [gumshoe.subject :as subject]
            [gumshoe.theme :as theme]))

;; ---------------------------------------------------------------------------
;; Situations -> plain words and the probe that answers them (pure).

(def situation-text
  {:crash-looping "container is crash-looping"
   :image-pull-error "image can not be pulled"
   :oom-killed "container was OOM-killed"
   :pending "pod can not be scheduled"
   :failed "pod failed"
   :not-ready "not all containers are ready"
   :disk-pressure "node is under disk pressure"
   :memory-pressure "node is under memory pressure"
   :pid-pressure "node is under PID pressure"
   :cordoned "node is cordoned (unschedulable)"
   :unbound "PersistentVolumeClaim is not bound"
   :released "PersistentVolume is Released - its claim is gone but the data (and the ceph image) remains"
   :volume-failed "PersistentVolume is Failed"
   :none-ready "no replicas are ready"
   :degraded "some replicas are not ready"
   :at-max "HorizontalPodAutoscaler is pegged at its maximum replicas"
   :job-failed "Job has failed"})

(def ^:private situation->probe
  "The probe most likely to explain each situation - surfaced automatically and
   marked as recommended in the menu."
  {:crash-looping :logs-previous
   :image-pull-error :describe
   :oom-killed :describe
   :pending :describe
   :failed :logs
   :not-ready :describe
   :none-ready :describe
   :degraded :describe})

(defn recommended-probe
  "The probe recommended for an object in situation, or nil."
  [situation]
  (get situation->probe situation))

;; ---------------------------------------------------------------------------
;; Probes: live, foreground kubectl views. Snapshots (--tail, describe, top)
;; print and return to the loop; --follow streams until Ctrl-C (unbounded, by
;; design). Every one runs through the streaming path, so nothing is cut off.

(defn with-context
  "A kubectl argv pinned to the investigation's context and (when given) namespace
   - the building block for a probe's :args. Public so a plugin probe builds its
   command the same way the built-ins do."
  [context namespace & args]
  (into ["kubectl" (str "--context=" context)]
        (concat (when namespace [(str "--namespace=" namespace)]) args)))

(def built-in-probes
  [{:key :logs-previous :label "📜 previous logs (the crash)" :kinds #{"Pod"}
    :args (fn [ctx {:keys [namespace name]}]
            (with-context ctx namespace "logs" name "--previous" "--all-containers" "--tail=200"))}
   {:key :logs :label "📄 recent logs" :kinds #{"Pod"}
    :args (fn [ctx {:keys [namespace name]}]
            (with-context ctx namespace "logs" name "--all-containers" "--tail=200"))}
   {:key :logs-follow :label "📡 follow logs live (Ctrl-C to return)" :kinds #{"Pod"}
    :args (fn [ctx {:keys [namespace name]}]
            (with-context ctx namespace "logs" name "--all-containers" "--tail=50" "--follow"))}
   {:key :describe :label "🔬 describe (events, conditions, details)" :kinds :any
    :args (fn [ctx {:keys [kind namespace name]}]
            (with-context ctx namespace "describe" (subject/kind->type kind) name))}
   {:key :top :label "📊 resource usage (top)" :kinds #{"Pod" "Node"}
    :args (fn [ctx {:keys [kind namespace name]}]
            (if (= "Node" kind)
              (with-context ctx nil "top" "node" name)
              (with-context ctx namespace "top" "pod" name "--containers")))}
   {:key :yaml :label "📃 full YAML" :kinds :any
    :args (fn [ctx {:keys [kind namespace name]}]
            (with-context ctx namespace "get" (subject/kind->type kind) name "--output=yaml"))}])

(defonce ^:private extra-probes (atom []))

(defn register-probe!
  "Registers a drill-down probe: {:key :label :kinds :args :tools}. :kinds is :any
   or a set of subject kinds it applies to; :args is (fn [context subject] -> argv)
   (use `with-context` to build a kubectl command, or return any argv - a probe
   may combine tools). :tools is an optional list of binaries the probe needs; the
   probe is only offered when they are all installed, so a tool package brings its
   probes and the menu never lists an action that can't run. A plugin adds actions
   like a HelmRelease's flux reconcile status or a pod's /healthz."
  [probe]
  (swap! extra-probes conj probe))

(defn probes
  "The built-in probes plus every plugin-registered one."
  []
  (concat built-in-probes @extra-probes))

(defn applicable-probes
  "The probes that make sense for a kind, recommended one first: the kind matches
   and every tool the probe needs is installed."
  [kind recommended]
  (let [applicable (filter #(and (or (= :any (:kinds %)) (contains? (:kinds %) kind))
                                 (every? command/installed? (:tools %)))
                           (probes))]
    (sort-by #(if (= recommended (:key %)) 0 1) applicable)))

;; ---------------------------------------------------------------------------
;; The menu (pure): what you can do from a focus, ordered so the smart move is
;; on top - recommended probe, then the rest, then related objects to pivot to
;; (already unhealthy-first), then navigation.

(def ^:private critical-situations
  "The situations that read as an outage rather than a warning - shown in red so
   the worst related objects jump out of the menu."
  #{:crash-looping :oom-killed :image-pull-error :failed :none-ready :unbound :volume-failed})

(defn- situation-severity
  "The severity a situation reads as: nil for healthy or unknown, :critical
   for one of critical-situations, else :warning."
  [situation]
  (cond
    (or (nil? situation) (= :ok situation)) nil
    (contains? critical-situations situation) :critical
    :else :warning))

(defn- situation-color
  "text coloured by the severity of situation, plain when it has none."
  [situation text]
  (case (situation-severity situation)
    :critical (stdout/red text)
    :warning (stdout/yellow text)
    text))

(defn- situation-marker
  "A colored icon leading a menu item, so an operator scans for the problem
   instead of reading every line. Blank for a healthy or unknown object."
  [situation]
  (case (situation-severity situation)
    :critical (str (stdout/red (theme/marker :critical)) " ")
    :warning (str (stdout/yellow (theme/marker :warning)) " ")
    ""))

(defn- situation-badge
  "The badge a menu item ends with, naming the situation in its colour, or
   the empty string for a healthy or unknown object."
  [situation]
  (if (situation-severity situation)
    (str "  " (situation-color situation (str "· " (get situation-text situation (name situation)))))
    ""))

(defn unsupported-text
  "How the drill-down names a kind it cannot read."
  [kind]
  (str "unsupported kind " kind))

(defn menu-items
  "The items of the drill-down menu for focus: its probes, the recommended
   one marked, the objects it relates to (a kind the drill-down cannot read
   named as unsupported), the ways back along trail, and done."
  [{:keys [subject situation edges]} trail]
  (let [recommended (recommended-probe situation)
        probe-items (for [probe (applicable-probes (:kind subject) recommended)]
                      {:type :probe :probe probe
                       :label (str (:label probe)
                                   (when (= (:key probe) recommended) "   ⭐ recommended"))})
        edge-items (for [edge edges
                         :let [kind (-> edge :subject :kind)]]
                     (if (subject/readable? kind)
                       {:type :pivot :subject (:subject edge)
                        :label (str (situation-marker (:situation edge))
                                    "➜ " (:relation edge) ": " (subject/display (:subject edge))
                                    (situation-badge (:situation edge)))}
                       {:type :unsupported :subject (:subject edge)
                        :label (str "· " (:relation edge) ": " (subject/display (:subject edge))
                                    "  · " (unsupported-text kind))}))]
    (vec (concat probe-items
                 edge-items
                 (when (seq trail) [{:type :back :label "⬆ back to the previous subject"}])
                 (when (> (count trail) 1) [{:type :jump :label "⏮ jump back to an earlier subject"}])
                 [{:type :done :label "✓ done - end the investigation"}]))))

;; ---------------------------------------------------------------------------
;; Hostname matching (pure): resolve a customer-reported host to the routes that
;; serve it, wildcards included.

(defn normalize-host
  "A hostname as DNS compares it: trimmed, lower-cased and without the
   trailing dot of a fully qualified name. Hostnames are case-insensitive,
   and an operator may type or paste one in any case."
  [host]
  (let [host (str/lower-case (str/trim (str host)))]
    (if (str/ends-with? host ".") (subs host 0 (dec (count host))) host)))

(defn- wildcard-suffix
  "The \".example.org\" a \"*.example.org\" pattern matches under, or nil
   for a pattern without a leading wildcard label."
  [pattern]
  (when (str/starts-with? pattern "*.") (subs pattern 1)))

(defn host-matches?
  "Whether a Gateway API hostname serves host. A wildcard matches any number
   of labels in front of its suffix, as the HTTPRoute hostnames field defines:
   \"*.example.org\" serves a.example.org and a.b.example.org, never
   example.org itself."
  [pattern host]
  (let [pattern (normalize-host pattern)
        host (normalize-host host)]
    (or (= pattern host)
        (boolean (when-let [suffix (wildcard-suffix pattern)]
                   (and (str/ends-with? host suffix) (not= host (subs suffix 1))))))))

(defn ingress-host-matches?
  "Whether an Ingress rule's host serves host. An Ingress wildcard covers
   exactly one DNS label: \"*.example.org\" serves a.example.org, never
   a.b.example.org nor example.org."
  [pattern host]
  (let [pattern (normalize-host pattern)
        host (normalize-host host)]
    (or (= pattern host)
        (boolean (when-let [suffix (wildcard-suffix pattern)]
                   (and (str/ends-with? host suffix)
                        (let [label (subs host 0 (- (count host) (count suffix)))]
                          (and (seq label) (not (str/includes? label "."))))))))))

(defn routes-for-host
  "Pure: the HTTPRoute items whose hostnames serve the given host."
  [route-items host]
  (filter (fn [route]
            (some #(host-matches? % host) (-> route :spec :hostnames)))
          route-items))

(defn ingresses-for-host
  "Pure: the Ingress items whose rules serve the given host - the classic path
   for a customer-reported URL that is not fronted by Gateway API."
  [ingress-items host]
  (filter (fn [ingress]
            (some #(ingress-host-matches? % host) (keep :host (-> ingress :spec :rules))))
          ingress-items))

(defn parse-top-usage
  "Pure: a compact usage string from a `kubectl top --no-headers` line. A pod
   line is NAME CPU MEM; a node line is NAME CPU CPU% MEM MEM%. nil when the line
   is empty or malformed (no metrics-server, a dead pod), so usage is shown only
   when it is real."
  [kind line]
  (let [fields (remove str/blank? (str/split (str/trim (str line)) #"\s+"))]
    (case kind
      "Pod" (when (>= (count fields) 3)
              (format "cpu %s · mem %s" (nth fields 1) (nth fields 2)))
      "Node" (when (>= (count fields) 5)
               (format "cpu %s (%s) · mem %s (%s)"
                       (nth fields 1) (nth fields 2) (nth fields 3) (nth fields 4)))
      nil)))

;; ---------------------------------------------------------------------------
;; Session state: the trail is saved on exit so an investigation can be resumed
;; where it left off - keeping context across a closed terminal, not just within
;; one run. Subjects are plain {:kind :namespace :name} maps, so this is just
;; EDN. Best-effort: a failure to save or load never breaks an investigation.

(def ^:private state-file "recordings/last-investigation.edn")

(defn save-trail!
  "Writes the trail to path as EDN (briko.edn/write-string, so whatever
   print vars are bound it reads back whole) in one atomic rename
   (briko.fs), unsynced, since losing it costs only the resume."
  ([trail] (save-trail! state-file trail))
  ([path trail]
   (try
     (fs/create-dirs (fs/parent path))
     (bfs/atomic-write! (str path) (edn/write-string {:trail (vec trail)}) {:fsync? false})
     (catch Exception _ nil))))

(defn load-trail
  "The trail save-trail! wrote to path, read by briko.edn within its default
   bounds, or nil when it is missing or does not read."
  ([] (load-trail state-file))
  ([path]
   (try
     (when (fs/exists? path)
       (:trail (edn/read-file (str path))))
     (catch Exception _ nil))))

;; ---------------------------------------------------------------------------
;; Live fetching and the loop (impure).

(defn- fetch-object
  "The object subject names, or nil when it could not be read. A kind the
   drill-down cannot read is never asked for, so kubectl never sees an empty
   type."
  [context {:keys [kind namespace name]}]
  (when (subject/readable? kind)
    (let [type (subject/kind->type kind)]
      (if (str/blank? (str namespace))
        (kubectl/get-cluster-resource context type name)
        (kubectl/get-namespaced-resource context namespace type name)))))

(defn- pod-subject
  "The subject naming pod."
  [pod]
  (subject/subject "Pod" (kubectl/namespace-of pod) (kubectl/name-of pod)))

(defn- unhealthy-first
  "pods with the ones whose situation is not :ok first."
  [pods]
  (sort-by #(if (= :ok (subject/situation "Pod" %)) 1 0) pods))

(defn- label-selector
  "labels written as a kubectl label selector, k=v pairs joined by commas."
  [labels]
  (str/join "," (map (fn [[k v]] (str (name k) "=" v)) labels)))

(defn- selected-pods
  "The pods of namespace whose labels match, read in that namespace only: a
   workload's and a Service's selector never reach another namespace."
  [context namespace labels]
  (when (seq labels)
    (->> (kubectl/items-of (kubectl/get-namespaced-selected context namespace "pods" (label-selector labels)))
         (filter #(= namespace (kubectl/namespace-of %)))
         (unhealthy-first))))

(def ^:private related-cap 12)

(defn- pod-edges-from
  "Edges under relation to at most related-cap of pods, each with its
   situation."
  [relation pods]
  (for [pod (take related-cap pods)]
    {:relation relation :subject (pod-subject pod) :situation (subject/situation "Pod" pod)}))

(defn- exposed-by
  "An `exposed by` edge to object, a kind such as Service or Ingress."
  [kind object]
  {:relation "exposed by"
   :subject (subject/subject kind (kubectl/namespace-of object) (kubectl/name-of object))})

(defn- routed-by!
  "The HTTPRoutes that send traffic to a service, read in every namespace: a
   route may reference a Service of another namespace that a ReferenceGrant
   allows."
  [context namespace name]
  (let [service (subject/subject "Service" namespace name)]
    (for [route (kubectl/items-of (kubectl/get-all context (subject/kind->type "HTTPRoute")))
          :when (subject/exposes-service? "HTTPRoute" route service)]
      (exposed-by "HTTPRoute" route))))

(defn- ingressed-by!
  "The Ingresses that send traffic to a service, read in its namespace only:
   an Ingress backend names a Service of the Ingress's own namespace."
  [context namespace name]
  (let [service (subject/subject "Service" namespace name)]
    (for [ingress (kubectl/items-of (kubectl/get-namespaced context namespace "ingresses"))
          :when (subject/exposes-service? "Ingress" ingress service)]
      (exposed-by "Ingress" ingress))))

(defonce ^:private extra-fetched-edges (atom {}))

(defn register-fetched-edges!
  "Registers an edge builder for a kind that has to ASK the cluster:
   (fn [context subject object] -> seq of {:relation \"...\" :subject <subject>}).

   The pure builder on register-kind! covers everything derivable from the object
   in hand. This is for the rest - a reverse lookup, a label query, anything only
   the apiserver can answer. A StageSet reaching its StageInventories is the
   shape: a shard's name carries a hash of the (StageSet, stage, shard) tuple, so
   there is nothing to derive and the cluster has to be asked.

   Several builders may serve one kind; their edges follow the built-in ones in
   registration order."
  [kind builder]
  {:pre [(string? kind) (fn? builder)]}
  (swap! extra-fetched-edges update kind (fnil conj []) builder))

(defn edge-lookup
  "Runs one lookup of related objects under strict reads: {:edges [..]} when
   every read it made answered, or {:unread {:what what :why <message>}} when
   one did not. A read RBAC forbids, a timeout or an unreachable API throws
   under strict reads, so it is reported as unread and never taken for an
   object with nothing related. A read that answers that the resource type is
   not served still answers, with nothing. The edges are realized inside, so
   a read that fails midway through a lazy seq is caught here, and capped, so
   no single lookup buries the trail."
  [what thunk]
  (try
    {:edges (vec (take related-cap (binding [kubectl/*strict-reads* true] (vec (thunk)))))}
    (catch Exception e
      {:unread {:what what :why (or (ex-message e) (str (class e)))}})))

(defn- merge-lookups
  "The edges of every lookup together, and the unread entry of each lookup
   that has one."
  [lookups]
  {:edges (vec (mapcat :edges lookups))
   :unread (vec (keep :unread lookups))})

(defn plugin-fetched-edges-result
  "The registered cluster-querying edges for a subject as {:edges [..]
   :unread [{:what :why} ..]}. Each builder runs on its own under strict
   reads: one whose read did not answer costs its own edges and is named
   under :unread, while the rest of the drill-down carries on."
  [context {:keys [kind] :as subject} object]
  (merge-lookups
   (for [builder (get @extra-fetched-edges kind)]
     (edge-lookup (format "what relates to this %s" kind)
                  #(builder context subject object)))))

(defn- unread-line
  "The line that says a related read did not answer and why."
  [{:keys [what why]}]
  (format "could not read %s: %s - what relates to it there is unknown" what why))

(defn plugin-fetched-edges
  "The registered cluster-querying edges for a subject, read as
   plugin-fetched-edges-result reads them. A builder whose read did not
   answer says so on stderr and contributes nothing."
  [context subject object]
  (let [{:keys [edges unread]} (plugin-fetched-edges-result context subject object)]
    (doseq [u unread]
      (stdout/err-println (stdout/yellow (str "  " (unread-line u)))))
    edges))

(defn- built-in-lookups
  "The built-in cluster queries for a subject, each its own edge lookup so
   one unanswered read costs only its own edges."
  [context {:keys [kind namespace name]} object]
  (case kind
    "Pod"
    [(edge-lookup "the Services that select this pod"
                  #(for [service (kubectl/items-of (kubectl/get-namespaced context namespace "services"))
                         :when (subject/service-selects-pod? service object)]
                     {:relation "member of" :subject (subject/subject "Service" namespace (kubectl/name-of service))}))]
    "Node"
    [(edge-lookup "the pods on this node"
                  #(pod-edges-from "hosts pod" (unhealthy-first (kubectl/items-of (kubectl/pods-on-node context name)))))]
    ("Deployment" "StatefulSet" "DaemonSet" "ReplicaSet" "Job")
    [(edge-lookup "the pods of this workload"
                  #(pod-edges-from "pod" (selected-pods context namespace (-> object :spec :selector :matchLabels))))]
    "Service"
    [(edge-lookup "the HTTPRoutes that expose this Service"
                  #(routed-by! context namespace name))
     (edge-lookup "the Ingresses that expose this Service"
                  #(ingressed-by! context namespace name))
     (edge-lookup "the backend pods of this Service"
                  #(pod-edges-from "backend pod" (selected-pods context namespace (-> object :spec :selector))))]
    []))

(defn fetched-edges
  "Related subjects that need a cluster query, as {:edges [..] :unread
   [{:what :why} ..]}: a node's pods, a workload's pods, a service's backends
   and what fronts it, plus whatever a plugin registered for this kind.
   Unhealthy-first and capped, so a busy node does not bury the trail. Every
   query reads strictly, so one that did not answer is named under :unread
   instead of showing as nothing related."
  [context subject object]
  (let [built-in (merge-lookups (built-in-lookups context subject object))
        plugins (plugin-fetched-edges-result context subject object)]
    {:edges (into (:edges built-in) (:edges plugins))
     :unread (into (:unread built-in) (:unread plugins))}))

(defn- collapse-replicaset!
  "Rewrites an 'owned by ReplicaSet' edge to its Deployment, so the operator
   pivots straight to the workload that matters instead of the intermediate
   ReplicaSet."
  [context edge]
  (if (= "ReplicaSet" (-> edge :subject :kind))
    (if-let [owner (first (subject/owner-edges (fetch-object context (:subject edge))))]
      (assoc edge :subject (:subject owner))
      edge)
    edge))

(defn- unfetched
  "Why fetch-object returned nil for subject: {:missing? true} only when a
   strict read answered that no such object exists, else {:unread? true},
   since the plain getters return nil for a timeout, a refused permission
   or an unreachable API as well as for NotFound."
  [context {:keys [kind namespace name]}]
  (if (= :absent (kubectl/presence context {:type (subject/kind->type kind)
                                             :namespace (when-not (str/blank? (str namespace)) namespace)
                                             :name name}))
    {:missing? true}
    {:unread? true}))

(defn focus!
  "Everything the drill-down shows for subject: {:subject :object :facts
   :situation :edges :unread-edges}, or {:subject .. :unsupported? true} for
   a kind it cannot read, {:missing? true} when the cluster answered that the
   object does not exist and {:unread? true} when its read did not answer."
  [context subject]
  (if-not (subject/readable? (:kind subject))
    {:subject subject :unsupported? true}
    (let [object (fetch-object context subject)]
      (if (nil? object)
        (assoc (unfetched context subject) :subject subject)
        (let [object-edges (map #(collapse-replicaset! context %)
                                (subject/object-edges (:kind subject) object))
              {:keys [edges unread]} (fetched-edges context subject object)]
          {:subject subject
           :object object
           :facts (subject/facts (:kind subject) object)
           :situation (subject/situation (:kind subject) object)
           :edges (concat object-edges edges)
           :unread-edges unread})))))

(defn warning-events-args
  "The kubectl argv listing the Warning events about subject. Events are
   selected by the involved object's kind as well as its name, because a
   Deployment, its Service and its HorizontalPodAutoscaler often share one
   name. A namespaced object's events live in its namespace. A
   cluster-scoped object's (a node's) are recorded in the default namespace,
   so they are searched across all namespaces, where the kind keeps a
   namespaced object of the same name out."
  [context {:keys [kind namespace name]}]
  (let [scope (if (str/blank? (str namespace)) ["--all-namespaces"] [(str "--namespace=" namespace)])]
    (into ["kubectl" (str "--context=" context)]
          (concat scope
                  ["get" "events"
                   (str "--field-selector=involvedObject.kind=" kind ",involvedObject.name=" name ",type=Warning")
                   "--output=custom-columns=REASON:.reason,MESSAGE:.message" "--no-headers"]))))

(defn- recent-warnings
  "The recent Warning events about this object - the concise smoking gun,
   captured (so it is time-bounded) rather than the whole describe output."
  [context subject]
  (let [args (warning-events-args context subject)]
    (->> (apply shell/stdout-of args)
         str/split-lines
         (remove str/blank?)
         (take-last 5))))

(defn- auto-surface!
  "For a subject that looks wrong, show the evidence a good SRE would reach for
   first, without being asked: the recent Warning events, plus the crash logs
   when it is crash-looping."
  [context focus]
  (let [subject (:subject focus)
        warnings (recent-warnings context subject)]
    (when (seq warnings)
      (stdout/err-println (str "  " (stdout/bold "recent warnings:")))
      (doseq [line warnings] (stdout/err-println (str "    " line))))
    (when (= :crash-looping (:situation focus))
      (stdout/err-println (str "  " (stdout/bold "last crash logs:")))
      (apply shell/run-with-output
             (with-context context (:namespace subject) "logs" (:name subject)
                           "--previous" "--tail=20" "--all-containers")))))

(defn- usage-line
  "Live resource usage for a pod or node, from `kubectl top` - so the facts panel
   shows what it is actually using next to its limits (a memory limit means
   little without the number beside it). Captured, so it is time-bounded; nil
   when metrics are unavailable, never an error."
  [context {:keys [kind namespace name]}]
  (case kind
    "Pod" (parse-top-usage "Pod" (apply shell/stdout-of
                                        (with-context context namespace "top" "pod" name "--no-headers")))
    "Node" (parse-top-usage "Node" (apply shell/stdout-of
                                          (with-context context nil "top" "node" name "--no-headers")))
    nil))

(defn- render!
  "Prints the focus on stderr: a section naming the subject, its facts, its
   usage, and every related read that did not answer."
  [context focus]
  (let [{:keys [subject facts situation]} focus]
    (stdout/print-section (str "🔬 " (subject/display subject)))
    (doseq [[label value] facts]
      (stdout/err-println (format "  %-14s %s" (str label ":") value)))
    (when-let [usage (usage-line context subject)]
      (stdout/err-println (format "  %-14s %s" "usage:" usage)))
    (doseq [u (:unread-edges focus)]
      (stdout/error (unread-line u)))
    (when (and situation (not= :ok situation))
      (stdout/warn (get situation-text situation (name situation)))
      (auto-surface! context focus))))

(defn- choose!
  "The menu item the operator picks for focus, or nil when the picker is
   left without a choice."
  [focus trail]
  (let [items (menu-items focus trail)
        ;; fzf --ansi returns the selected line without its color codes, so items
        ;; are keyed by the stripped label to be found again.
        by-label (into {} (map (fn [item] [(text/strip-escapes (:label item)) item])) items)]
    (get by-label (fuzzy/select-single "next" (map :label items)))))

(defn- run-probe!
  "Prints a section naming probe and runs its kubectl view of subject in the
   foreground."
  [context subject probe]
  (stdout/print-section (str "▶ " (:label probe)))
  (apply shell/run-with-output ((:args probe) context subject)))

(defn trail-jump
  "The loop state to resume at breadcrumb `i`: that subject becomes the focus and
   the trail rewinds to everything before it - so landing there is exactly the
   state the operator had when they first stood on it."
  [trail i]
  {:subject (nth trail i)
   :trail (subvec (vec trail) 0 i)})

(defn- choose-jump!
  "Lets the operator pick any earlier subject in the trail (numbered as in the
   summary) and returns the state to resume there, or nil when they back out - so
   a deep drill-down can rewind many levels at once, not just one."
  [trail]
  (let [labelled (map-indexed (fn [i s] [(format "%d. %s" (inc i) (subject/display s)) i]) trail)
        by-label (into {} labelled)]
    (when-let [i (get by-label (fuzzy/select-single "jump back to" (map first labelled)))]
      (trail-jump trail i))))

(defn- summarise!
  "Saves trail for --resume and prints it on stderr, with how to resume and
   where the reproducer follows."
  [trail]
  ;; persist the trail so ./investigate --resume can pick up here next time
  (save-trail! trail)
  (stdout/print-section "🧭 Investigation trail")
  (doseq [[i s] (map-indexed vector trail)]
    (stdout/err-println (format "  %d. %s" (inc i) (subject/display s))))
  (stdout/err-println "")
  (stdout/err-println "resume this exactly where you left off with ./investigate --resume")
  (stdout/err-println (str/join "\n" (text/wrap "the exact kubectl calls are offered as a reproducer below - keep them with the incident notes" (stdout/width))))
  true)

(defn investigate!
  "Runs the drill-down loop from a starting subject, optionally seeded with a
   breadcrumb trail (for --resume). Returns true when every subject it
   focused on was read - an object found absent counts as read - and every
   lookup of what relates to them answered, so the harness closes on a green
   banner and offers the reproducer of everything it ran. A subject whose
   read did not answer is reported as unread, never as deleted, and a lookup
   of related objects that did not answer is named; either makes it return
   false. A subject of a kind the drill-down cannot read is named as
   unsupported and costs nothing: nothing was asked of the cluster."
  ([context start] (investigate! context start []))
  ([context start initial-trail]
   (stdout/print-section "🔦 Drill-down investigation")
   (stdout/err-println "  pivot to a related object to follow the thread, run a probe to look closer,")
   (stdout/err-println "  or end the investigation - nothing here changes anything.")
   (loop [subject start
          trail (vec initial-trail)
          read-all? true]
    (let [focus (stdout/with-spinner (str "gathering " (subject/display subject))
                                     #(focus! context subject))
          finish (fn [trail read-all?] (and (summarise! trail) read-all?))]
      (cond
        (:unread? focus)
        (do (stdout/error (format "could not read %s - kubectl did not answer or was refused; nothing is known about it"
                                  (subject/display subject)))
            (if (seq trail)
              (recur (peek trail) (pop trail) false)
              (finish [subject] false)))

        (:unsupported? focus)
        (do (stdout/warn (format "%s is of an %s - gumshoe has no type to read it with"
                                 (subject/display subject) (unsupported-text (:kind subject))))
            (if (seq trail)
              (recur (peek trail) (pop trail) read-all?)
              (finish [subject] read-all?)))

        (:missing? focus)
        (do (stdout/warn (format "%s not found - it may have just been deleted" (subject/display subject)))
            (if (seq trail)
              (recur (peek trail) (pop trail) read-all?)
              (finish [subject] read-all?)))

        :else
        (do
          (render! context focus)
          (let [read-all? (and read-all? (empty? (:unread-edges focus)))
                item (choose! focus trail)]
            (case (:type item)
              (nil :done) (finish (conj trail subject) read-all?)
              :back (recur (peek trail) (pop trail) read-all?)
              :jump (if-let [dest (choose-jump! trail)]
                      (recur (:subject dest) (:trail dest) read-all?)
                      (recur subject trail read-all?))
              :probe (do (run-probe! context subject (:probe item))
                         (recur subject trail read-all?))
              :unsupported (do (stdout/warn (format "%s is of an %s - gumshoe has no type to read it with"
                                                    (subject/display (:subject item))
                                                    (unsupported-text (-> item :subject :kind))))
                               (recur subject trail read-all?))
              :pivot (recur (:subject item) (conj trail subject) read-all?)))))))))
