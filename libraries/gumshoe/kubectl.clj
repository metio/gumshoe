;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns gumshoe.kubectl
  "kubectl wrappers plus pure helpers over parsed resource lists.

   Functions that talk to a cluster take an explicit context; everything else
   is a pure transformation over already-fetched data, so it stays testable."
  (:require [babashka.fs :as fs]
            [briko.clock :as clock]
            [briko.fs :as bfs]
            [briko.json :as briko-json]
            [briko.lru :as lru]
            [briko.net :as net]
            [briko.process :as briko]
            [clojure.string :as str]
            [gumshoe.concurrent :as concurrent]
            [gumshoe.json :as json]
            [gumshoe.offline :as offline]
            [gumshoe.reads.result :as result]
            [gumshoe.shell :as shell]
            [gumshoe.stdout :as stdout]))

;; ---------------------------------------------------------------------------
;; pure helpers over parsed resources

(defn items-of
  "The item seq of a resource list, accepting both parsed lists and plain seqs."
  [resource-list]
  (or (:items resource-list) resource-list))

(defn name-of
  "The name of the object item."
  [item] (-> item :metadata :name))
(defn namespace-of
  "The namespace of the object item, nil for a cluster-scoped one."
  [item] (-> item :metadata :namespace))

(defn namespace-name-of
  "The namespace/name of the object item."
  [item]
  (format "%s/%s" (namespace-of item) (name-of item)))

(defn names-of
  "The names of the items of resource-list, once each, in order."
  [resource-list]
  (vec (distinct (map name-of (items-of resource-list)))))

(defn namespaces-of
  "The namespaces of the items of resource-list, once each, in order."
  [resource-list]
  (vec (distinct (map namespace-of (items-of resource-list)))))

(defn namespaces-names
  "The namespace/name of every item of resource-list, once each, in order."
  [resource-list]
  (vec (distinct (map namespace-name-of (items-of resource-list)))))

(defn filter-list
  "The items of resource-list that satisfy predicate."
  [resource-list predicate]
  (filter predicate (items-of resource-list)))

(defn find-item
  "The item with the given namespace/name (or plain name for cluster-scoped)."
  [resource-list namespace-name]
  (first (filter-list resource-list #(or (= namespace-name (namespace-name-of %))
                                         (= namespace-name (name-of %))))))

(defn workload-of
  "The workload that owns a pod, as \"Kind/name\". A Deployment's pods are owned
   by a ReplicaSet named after the Deployment plus the pod-template-hash, so the
   hash is stripped to count every revision of one Deployment as one workload."
  [pod]
  (let [owner (first (filter :controller (-> pod :metadata :ownerReferences)))
        hash (get-in pod [:metadata :labels :pod-template-hash])]
    (cond
      (nil? owner) (str "Pod/" (name-of pod))
      (and (= "ReplicaSet" (:kind owner)) hash (str/ends-with? (:name owner) (str "-" hash)))
      (str "Deployment/" (subs (:name owner) 0 (- (count (:name owner)) (inc (count hash)))))
      :else (str (:kind owner) "/" (:name owner)))))

(defn namespace-name-map
  "The map {:namespace .. :name ..} for a \"namespace/name\" string, split at
   the first slash. It is a map, so destructure it by key:
   (let [{:keys [namespace name]} (namespace-name-map target)] ..)."
  [namespace-name]
  (let [[namespace name] (str/split namespace-name #"/" 2)]
    {:namespace namespace :name name}))

(defn split-namespace-name
  "Deprecated alias of namespace-name-map: returns the map
   {:namespace .. :name ..}, never a pair, so destructure it by key."
  {:deprecated "2026.11 - use namespace-name-map"}
  [namespace-name]
  (namespace-name-map namespace-name))


(defn taint->str
  "A taint as kubectl writes it: key=value:effect, or key:effect without a
   value."
  [{:keys [key value effect]}]
  (if (str/blank? (str value))
    (format "%s:%s" key effect)
    (format "%s=%s:%s" key value effect)))

(defn taints-of
  "The taints of node, each as taint->str writes it."
  [node]
  (mapv taint->str (-> node :spec :taints)))

(defn taint-removal-spec
  "kubectl removes a taint by its 'key:effect' (the value must not appear),
   derived here from the 'key[=value]:effect' display form."
  [taint]
  (let [[key-value effect] (str/split (str taint) #":" 2)
        key (first (str/split key-value #"=" 2))]
    (str key ":" effect)))

(defn nodes-with-taints
  "The names of the nodes of nodes-list that carry a taint."
  [nodes-list]
  (names-of (filter-list nodes-list #(seq (-> % :spec :taints)))))

(defn unschedulable-nodes
  "The names of the nodes of nodes-list that are cordoned."
  [nodes-list]
  (names-of (filter-list nodes-list #(true? (-> % :spec :unschedulable)))))

(defn schedulable-nodes
  "The names of the nodes of nodes-list that are not cordoned."
  [nodes-list]
  (names-of (filter-list nodes-list #(not (true? (-> % :spec :unschedulable))))))

(defn claimed-pvcs
  "Set of namespace/name for every PersistentVolumeClaim referenced by a pod:
   named in a persistentVolumeClaim volume, or created for a generic
   ephemeral volume, whose claim Kubernetes names <pod>-<volume>."
  [pods-list]
  (into #{}
        (for [pod (items-of pods-list)
              volume (-> pod :spec :volumes)
              :let [claim (or (-> volume :persistentVolumeClaim :claimName)
                              (when (:ephemeral volume)
                                (str (-> pod :metadata :name) "-" (:name volume))))]
              :when claim]
          (format "%s/%s" (namespace-of pod) claim))))

(defn unused-pvcs
  "Namespace/name of every PersistentVolumeClaim no pod refers to."
  [pvcs-list pods-list]
  (let [claimed (claimed-pvcs pods-list)]
    (vec (remove claimed (namespaces-names pvcs-list)))))

(defn terminating-namespaces
  "The names of the namespaces of namespaces-list in phase Terminating."
  [namespaces-list]
  (names-of (filter-list namespaces-list #(= "Terminating" (-> % :status :phase)))))

(defn remove-kubernetes-finalizer
  "Drops the 'kubernetes' finalizer that blocks namespace termination."
  [namespace-resource]
  (update-in namespace-resource [:spec :finalizers]
             (fn [finalizers] (vec (remove #{"kubernetes"} finalizers)))))

(defn service-port
  "Numeric port of the named port of a service."
  [service port-name]
  (->> (-> service :spec :ports)
       (filter #(= port-name (:name %)))
       first
       :port))

(defn service-port-or-first
  "The named port when present, otherwise the service's first port - so a
   port-forward always has something to target."
  [service port-name]
  (or (service-port service port-name)
      (-> service :spec :ports first :port)))

(defn pod-containers
  "Every container a pod spec declares, each with ::role: :container, :init,
   :sidecar for a native sidecar (an init container with restartPolicy
   Always, which runs for the pod's whole life and adds its requests to the
   pod's) or :ephemeral for a debug container added to a running pod."
  [pod]
  (let [spec (:spec pod)]
    (concat (map #(assoc % ::role :container) (:containers spec))
            (map #(assoc % ::role (if (= "Always" (:restartPolicy %)) :sidecar :init)) (:initContainers spec))
            (map #(assoc % ::role :ephemeral) (:ephemeralContainers spec)))))

(defn image-usage
  "Every image the given pods run, in any container, as rows
   {:image .. :count <containers running it> :roles #{<pod-containers roles>}},
   most used first."
  [pods-list]
  (->> (for [pod (items-of pods-list)
             container (pod-containers pod)]
         container)
       (group-by :image)
       (map (fn [[image containers]]
              {:image image :count (count containers) :roles (into (sorted-set) (map ::role) containers)}))
       (sort-by (juxt (comp - :count) :image))))

(defn image-counts
  "Frequencies of every image the given pods run, in any of their containers."
  [pods-list]
  (into {} (map (juxt :image :count)) (image-usage pods-list)))

(defn container-resource-rows
  "One row per container of the given pods that can declare resources -
   regular, init and native sidecar containers, never ephemeral ones - as
   {:namespace :pod :container :role :memory-request :memory-limit
    :cpu-request :cpu-limit}, a value nil when it is not set. A pod that
   sets pod-level resources (spec.resources, which the scheduler reserves
   for the whole pod) gets a row of its own first, with role :pod and
   container \"-\", so a pod budgeted only at that level does not read as
   one without requests."
  [pods-list]
  (for [pod (items-of pods-list)
        container (concat (when (seq (-> pod :spec :resources))
                            [{:name "-" ::role :pod :resources (-> pod :spec :resources)}])
                          (pod-containers pod))
        :when (not= :ephemeral (::role container))
        :let [{:keys [requests limits]} (:resources container)]]
    {:namespace (namespace-of pod)
     :pod (name-of pod)
     :container (:name container)
     :role (::role container)
     :memory-request (:memory requests)
     :memory-limit (:memory limits)
     :cpu-request (:cpu requests)
     :cpu-limit (:cpu limits)}))

(defn pods-with-image-pull-back-off
  "The namespace/name of every pod of pods-list with a container waiting in
   ImagePullBackOff."
  [pods-list]
  (namespaces-names
   (filter-list pods-list
                (fn [pod]
                  (some #(= "ImagePullBackOff" (-> % :state :waiting :reason))
                        (-> pod :status :containerStatuses))))))

(defn daemonset-pod?
  "Whether a DaemonSet owns pod."
  [pod]
  (boolean (some #(= "DaemonSet" (:kind %)) (-> pod :metadata :ownerReferences))))

(defn mirror-pod?
  "Whether pod is a mirror pod, the API server's copy of a static pod."
  [pod]
  (contains? (-> pod :metadata :annotations) (keyword "kubernetes.io/config.mirror")))

(defn drainable-pods
  "The pods a drain must evict: everything that is neither a daemonset pod
   nor a static mirror pod."
  [pods-list]
  (vec (remove #(or (daemonset-pod? %) (mirror-pod? %)) (items-of pods-list))))

(defn namespaces-with-ingress-host
  "The namespaces whose Ingresses serve the given host."
  [ingresses-list host]
  (vec (distinct (for [ingress (items-of ingresses-list)
                       rule (-> ingress :spec :rules)
                       :when (= host (:host rule))]
                   (namespace-of ingress)))))

(defn hpa-scaling-metrics
  "'<metric>/<target-type> (<metric-type>)' for every HPA metric. Resource
   metrics are named directly, Pods/Object/External metrics carry a nested
   metric name."
  [hpas-list]
  (vec (sort (distinct
              (for [hpa (items-of hpas-list)
                    metric (-> hpa :spec :metrics)
                    :let [type (:type metric)
                          spec (get metric (keyword (str/lower-case (str type))))
                          name (or (:name spec) (-> spec :metric :name))
                          target (-> spec :target :type)]
                    :when name]
                (format "%s/%s (%s)" name target type))))))

;; ---------------------------------------------------------------------------
;; talking to the cluster

(defn parse-json
  "Parses kubectl JSON output with keyword keys, strictly and within
   gumshoe.json/kubectl-output. Empty output (a missing CRD, a failed command)
   is nil, and truncated, malformed or over-limit output is nil rather than an
   exception - so one unreadable resource type degrades to no-evidence instead
   of crashing a whole investigation. Every read here keeps this contract; a
   caller that must tell a failed read from an empty one uses a -result read
   instead."
  [json-string]
  (json/parse-or-nil json-string json/kubectl-output))


(def current-config-args
  "Reads the kubeconfig's current context only, with its credentials redacted:
   without --raw kubectl prints REDACTED or DATA+OMITTED in place of every key,
   token and password, and --minify drops the other contexts, clusters and
   users. We only need two names, so no credential enters this process."
  ["kubectl" "config" "view" "--minify" "--output" "json"])

(def ^:dynamic *kubeconfig*
  "nil, or a delay of the kubeconfig current-config reads, so every reader
   inside one binding answers from one reading (see kube-connection)."
  nil)

(defn- current-config
  "The kubeconfig reduced to its current context, credentials redacted
   (current-config-args): *kubeconfig*'s value when it is bound, else what
   kubectl prints."
  []
  (if-let [config *kubeconfig*]
    @config
    (parse-json (apply shell/stdout-of current-config-args))))

(defn current-context
  "The name of the kubeconfig's current context."
  []
  (:current-context (current-config)))

(defn cluster-of
  "Pure: the cluster name the current context of a kubeconfig (as `kubectl
   config view` prints it) targets, or nil."
  [config]
  (let [context-name (:current-context config)]
    (-> (first (filter #(= (:name %) context-name) (:contexts config)))
        :context
        :cluster)))

(defn current-cluster
  "The name of the cluster the current kubectl context targets, verbatim from the
   kubeconfig. This is the operator's real cluster name; env.edn matches
   environments and capabilities against it."
  []
  (cluster-of (current-config)))

(def kubeconfig-args
  "Reads every context of the kubeconfig, with its credentials redacted as in
   current-config-args. A named context is looked up in it by name, so a
   kubeconfig whose current-context names nothing, which --minify refuses,
   still resolves a context it holds."
  ["kubectl" "config" "view" "--output" "json"])

(defn context-of
  "Pure: {:context :cluster} for the context named `context-name` in a
   kubeconfig (as `kubectl config view` prints it), or nil when it holds no
   context of exactly that name."
  [config context-name]
  (when-let [entry (first (filter #(= (:name %) context-name) (:contexts config)))]
    {:context context-name :cluster (get-in entry [:context :cluster])}))

(defn kube-connection
  "{:context :cluster} the kube context reaches, read from the kubeconfig
   once and without contacting any API server, or {:refusal <why>}.
   Without a name it is the current context and its cluster, as
   current-context and current-cluster answer them from one reading of the
   kubeconfig, so the two cannot describe two different moments of a
   kubeconfig the operator switched in between; a
   kubeconfig with no current context answers nil for both, as those do. A
   name is looked up among the kubeconfig's contexts, and one it does not
   hold is refused, as is a name that is not a non-blank string, so a
   mistyped context fails before anything reads or acts on a cluster."
  ([] (binding [*kubeconfig* (delay (parse-json (apply shell/stdout-of current-config-args)))]
        {:context (current-context) :cluster (current-cluster)}))
  ([context-name]
   (cond
     (nil? context-name) (kube-connection)
     (not (and (string? context-name) (not (str/blank? context-name))))
     {:refusal (format "the kube context must be a non-blank name, not %s" (pr-str context-name))}
     :else
     (let [config (parse-json (apply shell/stdout-of kubeconfig-args))]
       (or (context-of config context-name)
           {:refusal (if (nil? config)
                       (format "could not read the kubeconfig to find the kube context %s" context-name)
                       (format "the kubeconfig has no kube context named %s" context-name))})))))

(defn resource-and-subresource
  "A resource as a permission prerequisite names it, split into the resource
   and its subresource: \"pods/eviction\" -> [\"pods\" \"eviction\"],
   \"deployments\" -> [\"deployments\" nil]. `kubectl auth can-i` reads
   \"pods/eviction\" as the pod named eviction, so the subresource must go to
   it as --subresource."
  [resource]
  (let [[base sub] (str/split (str resource) #"/" 2)]
    [base (when-not (str/blank? sub) sub)]))

(defn can-i-args
  "The `kubectl auth can-i` arguments that ask whether the current user may
   perform verb on resource, which may name a subresource as
   \"deployments/scale\": across every namespace, or in namespace when one is
   given."
  ([verb resource] (can-i-args verb resource nil))
  ([verb resource namespace]
   (let [[base sub] (resource-and-subresource resource)]
     (cond-> ["auth" "can-i" verb base]
       sub (conj (str "--subresource=" sub))
       namespace (conj (str "--namespace=" namespace))
       (nil? namespace) (conj "--all-namespaces")
       true (conj "--quiet")))))

(defn can-i?
  "Whether the current user may perform verb on a single resource type,
   cluster wide. resource may name a subresource, as \"pods/eviction\".
   With a context, it asks as the user of that kube context."
  ([verb resource]
   (zero? (apply shell/exit-code-of "kubectl" (can-i-args verb resource))))
  ([context verb resource]
   (zero? (apply shell/exit-code-of "kubectl" (str "--context=" context) (can-i-args verb resource)))))

(declare ^:private request-timeout)

(defn can-i-in?
  "Whether the user of context may perform verb on resource in namespace.
   resource may name a subresource, as \"namespaces/finalize\". A check that
   did not answer is false, so a refusal built on it fails closed."
  [context verb resource namespace]
  (zero? (apply shell/exit-code-of "kubectl" (str "--context=" context) request-timeout
                (can-i-args verb resource namespace))))

(defn missing-rights
  "The [verb resource] pairs of checks the user of context may not perform in
   namespace, in order, asked concurrently. A check that did not answer counts
   as missing."
  [context namespace checks]
  (let [granted (concurrent/map-all (fn [[verb resource]] (can-i-in? context verb resource namespace)) checks)]
    (vec (keep (fn [[check ok?]] (when-not (true? ok?) check)) (map vector checks granted)))))

(defn can-exec?
  "Whether the current user may exec into a single resource type, as the
   user of context when one is given."
  ([resource] (can-i? "create" (str resource "/exec")))
  ([context resource] (can-i? context "create" (str resource "/exec"))))

(defn- answered-empty?
  "A failed kubectl get that still answered: the object or the resource type
   does not exist."
  [err]
  (boolean (re-find #"\(NotFound\)|doesn't have a resource type" (str err))))

(defn existence-of
  "Pure: the answer of a name-only existence read (`kubectl get ..
   --output=name`): true when it named something, false when it answered that
   nothing matches - a clean exit with no names, NotFound, or a resource type
   the API server does not have - and nil when it did not answer, so an
   unreachable or wedged API server is never read as an absence."
  [{:keys [exit out err]}]
  (cond
    (and (= 0 exit) (not (str/blank? out))) true
    (= 0 exit) false
    (answered-empty? err) false
    :else nil))

(defn resource-exists?
  "Whether a named cluster-scoped resource (e.g. a CRD) is present: true,
   false when the API server answered that it is absent, or nil when it did
   not answer. Bounded with a short request timeout so capability detection
   stays snappy against a wedged or unreachable API server."
  [type name]
  (existence-of (shell/execute "kubectl" "get" type name "--output=name" "--request-timeout=5s")))

(defn any-matching?
  "Whether any resource of `type` matches a label `selector`, across all namespaces
   - the existence check for a tool installed WITHOUT its own CRD, where a Helm
   chart instead labels its workloads (app.kubernetes.io/name=<tool>). Name-only and
   bounded with a short timeout, so capability detection stays snappy; runs against
   the current kubectl context, like resource-exists?. True, false for an answered
   no-match, or nil when the API server did not answer."
  [type selector]
  (existence-of (shell/execute "kubectl" "get" type "--all-namespaces"
                               (str "--selector=" selector)
                               "--output=name" "--request-timeout=5s")))

(defn serves-crd?
  "Whether the cluster serves a CRD by its full plural.group name (e.g.
   \"certificates.cert-manager.io\") - the existence check for an operator that
   installs its own CRD. True, false, or nil when the API server did not
   answer, as resource-exists? returns. A capability detector for such a tool is just
   #(serves-crd? \"…\"), the CRD-shaped sibling of resource-exists? and any-matching?."
  [crd]
  (resource-exists? "customresourcedefinition" crd))

(defn parse-api-resources
  "Parses `kubectl api-resources --no-headers` into a map from resource name to
   Kind, keyed by both the bare plural (\"pods\") and the group-qualified plural
   (\"helmreleases.helm.toolkit.fluxcd.io\"), so a lookup resolves whichever form
   a book wrote. Columns are NAME [SHORTNAMES] APIVERSION NAMESPACED KIND; the
   SHORTNAMES column is optional, so the stable fields are read from the edges -
   NAME first, then KIND, NAMESPACED, APIVERSION counted back from the right."
  [output]
  (into {}
        (for [line (str/split-lines (str output))
              :let [fields (str/split (str/trim line) #"\s+")
                    n (count fields)]
              :when (>= n 4)
              :let [resource (first fields)
                    kind (peek fields)
                    api-version (nth fields (- n 3))
                    group (when (str/includes? api-version "/")
                            (first (str/split api-version #"/")))]
              entry (cond-> [[resource kind]]
                      group (conj [(str resource "." group) kind]))]
          entry)))

(def ^:private incomplete-discovery-ttl-ms
  "How long a discovery that did not fully answer stands for the run before
   the next call asks again. Long enough that building one prerequisite list
   asks once, short enough that a recovered API is asked again later."
  60000)

(defn- now-ms
  "The time of the discovery cache: monotonic milliseconds."
  [] (quot (clock/mono-ns clock/system) 1000000))

(defrecord ^:private DiscoveryClock []
  ;; A record rather than a reify: babashka's satisfies? answers false for a
  ;; reified protocol, and briko.lru checks its :clock with satisfies?.
  clock/Clock
  (-wall-ms [_] (clock/wall-ms clock/system))
  (-mono-ns [_] (* 1000000 (long (now-ms))))
  (-sleep-ms [_ ms] (clock/sleep! clock/system ms)))

(def ^:private discovery-clock
  "The briko.clock/Clock of the discovery cache, whose monotonic reading is
   now-ms; it reads and waits on the wall clock as the system clock does."
  (->DiscoveryClock))

(def ^:private kube-contexts-cached
  "How many kube contexts' discoveries the cache keeps; the least recently
   used beyond that is asked again."
  256)

(defn- kinds-cache
  "An empty cache of discoveries by kube context, timed by now-ms."
  []
  (lru/cache kube-contexts-cached {:clock discovery-clock}))

(defonce ^:private resource-kinds-cache (kinds-cache))

(defn- kinds-discovery
  "One `kubectl api-resources` call, as {:kinds .. :complete? ..}, against
   context, or the current kube context when it is nil.
   kubectl exits non-zero while still printing every group it did read when
   one aggregated API is unavailable, so the output is parsed whatever the
   exit; only an exit 0 with kinds counts as a complete answer."
  [context]
  (let [{:keys [exit out]} (apply shell/execute (concat ["kubectl"]
                                                        (when context [(str "--context=" context)])
                                                        ["api-resources" "--no-headers"
                                                         "--request-timeout=5s"]))
        kinds (parse-api-resources out)]
    {:kinds kinds
     :complete? (and (= 0 exit) (boolean (seq kinds)))}))

(defn- discovery-ttl-ms
  "How long a discovery stands: a complete one for the run, an incomplete
   one for incomplete-discovery-ttl-ms."
  [{:keys [complete?]}]
  (when-not complete? incomplete-discovery-ttl-ms))

(defn resource-kinds
  "A map from resource name to Kind, discovered from `kubectl api-resources`.
   For labels only: a caller falls back to the raw resource name for a
   resource the map lacks instead of guessing a Kind. A complete discovery is
   cached for the run. A discovery that failed or answered only in part keeps
   what it read for incomplete-discovery-ttl-ms, so the labels of one
   prerequisite list trigger at most one call against an unreachable or
   partly unavailable API, and a later call asks again once that time has
   passed. Each kube context has its own entry; nil is the current one.
   Concurrent callers for one context wait for the discovery in flight
   instead of starting their own."
  ([] (resource-kinds nil))
  ([context]
   (:kinds (lru/through resource-kinds-cache context #(kinds-discovery context)
                        {:ttl-ms discovery-ttl-ms}))))

(defn resource-kind
  "The Kind the cluster reports for a resource name - \"pods\" -> \"Pod\",
   \"helmreleases.helm.toolkit.fluxcd.io\" -> \"HelmRelease\" - or nil when the API
   is unreachable or serves no such resource. The cluster's own discovery is the
   single source of truth for a resource's Kind; there is no hardcoded table to
   drift out of date. With a context, the discovery of that kube context."
  ([resource] (resource-kind nil resource))
  ([context resource] (get (resource-kinds context) resource)))

;; A bounded request timeout on every read means a wedged API server slows a
;; book down by seconds, never hangs it forever. It applies only to these
;; quick get calls - long-running work (port-forward, drain, exec, watches,
;; interactive sessions) streams through gumshoe.shell with no timeout and keeps
;; running for as long as it needs.
(def ^:private request-timeout "--request-timeout=30s")

(def ^:dynamic *strict-reads*
  "When true, a read that did not answer throws an ex-info carrying ::unread
   instead of returning nil or {:ok? false}. A read that answered that the
   object or the resource type does not exist still returns as it would
   unbound. select/listed binds it while it lists candidates, so an
   unreachable API is reported as such rather than as an empty list;
   gumshoe.mutation binds it around :derive and :precondition, and
   verify/eventually around every post-check.

   The strict readers are get-json, get-json-result, get-all, get-namespaced,
   get-namespaced-result, get-namespaced-resource, confirmed-absent? and
   helm-releases, and every function built on them inherits it. The other
   readers here (secret-names, tls-secrets, get-raw, raw-text, any-matching?,
   resource-kinds) ignore it."
  false)

(def ^:dynamic *read-cache*
  "nil, or a cache from read-cache that serves each read once while it is
   bound. A read is keyed by its whole kubectl argv - context, namespace,
   type, name, selectors and output format - so it is served only to a read
   of exactly the same thing. Only a read that answered is kept: one that
   exited cleanly with output that parses, or one that answered that its
   object or resource type does not exist. A read that did not answer is
   issued again by the next caller. Concurrent reads of the same argv wait
   for the one in flight instead of issuing their own.

   The entry is the raw result of the command, and each read interprets it
   as it would a fresh one, so a strict and a lax read of the same object
   share an entry and each keeps its own contract.

   The cached readers are those built on get-json, get-json-result and the
   namespaced reads: get-json, get-json-result, get-all, get-selected,
   get-namespaced-selected, get-cluster-resource, get-namespaced, get-namespaced-result,
   get-namespaced-resource, confirmed-absent? and pods-on-node. The other
   readers always read.

   Bind it for one unit of work whose reads must agree with one another and
   need not see a change made during it, and never across a change or a
   wait for one: gumshoe.mutation binds a fresh cache for each phase of a
   change and none around its post-checks, which poll the cluster."
  nil)

(def ^:private reads-cached
  "How many distinct reads one *read-cache* keeps. A unit of work reads far
   fewer; the bound only keeps a runaway loop from holding every answer it
   ever read."
  16384)

(defn read-cache
  "A fresh cache for *read-cache*: a briko.lru cache of reads by argv."
  []
  (lru/cache reads-cached))

(defn- did-not-answer
  "The ::unread exception a strict read throws for a kubectl get that did not
   answer."
  [exit err]
  (ex-info (format "kubectl get did not answer: %s"
                   (or (not-empty (str/trim (str err))) (str "exit " exit)))
           {::unread true :gumshoe.reads/unread true}))

(defn answered?
  "Whether the result of a kubectl get answered: it exited cleanly and its
   output parses, or it answered that its object or resource type does not
   exist."
  [{:keys [exit out err]}]
  (boolean (or (and (= 0 exit) (some? (parse-json out)))
               (answered-empty? err))))

(defn- answered-read?
  "Whether the result of the kubectl get argv answered (see answered?). A
   get with --ignore-not-found that exits cleanly with no output has also
   answered: kubectl prints nothing when the object it names does not
   exist."
  [argv {:keys [exit out] :as result}]
  (boolean (or (answered? result)
               (and (= 0 exit) (str/blank? out) (some #{"--ignore-not-found"} argv)))))

(defn- execute-read
  "The result of running the kubectl get argv, served from *read-cache* when
   it is bound and holds an answer for argv. Within one cache the first
   caller of an argv runs it and every concurrent caller waits for its
   result (briko.lru/through); a result that did not answer is delivered to
   them but not kept, so the next caller reads again. Inside
   gumshoe.offline/forbidding it refuses before the cache is consulted, so
   code that may not read is refused for a read the cache would have
   served as well as for one that would start kubectl."
  [argv]
  (offline/check! argv)
  (if-let [cache *read-cache*]
    (lru/through cache argv #(apply shell/execute argv) {:keep? #(answered-read? argv %)})
    (apply shell/execute argv)))

(defn- read-result
  "{:ok? <the read answered> :doc <the parsed document>} of a kubectl get.
   :ok? is true only when kubectl exited cleanly and its output parsed. Under
   *strict-reads* a read that is not ok? and did not answer that its object
   or resource type is absent throws."
  [& argv]
  (let [{:keys [exit out err]} (execute-read argv)
        doc (parse-json out)
        ok? (and (zero? exit) (some? doc))]
    (when (and *strict-reads* (not ok?) (not (answered-empty? err)))
      (throw (did-not-answer exit err)))
    {:ok? ok? :doc doc}))

(defn- read-json
  "The parsed output of a kubectl get, nil when it failed or did not parse.
   Under *strict-reads* a read that did not answer throws."
  [& argv]
  (cond
    *strict-reads* (let [{:keys [ok? doc]} (apply read-result argv)]
                     (when ok? doc))
    *read-cache* (parse-json (:out (execute-read argv)))
    :else (parse-json (apply shell/stdout-of argv))))

(defn get-json
  "Runs `kubectl get` with `args` - a type, names, selectors, a namespace, any
   flag - and returns the parsed JSON document, or nil when the read failed or
   its output did not parse (see parse-json). For a read no other function
   here wraps:

     (get-json context \"namespaces\" \"--selector=team=web\")"
  [context & args]
  (apply read-json "kubectl" (str "--context=" context) request-timeout
         "get" (concat args ["--output=json"])))

(defn get-json-result
  "Like get-json, but returns {:ok? <the read answered> :doc <the document>}.
   :ok? is true only when kubectl exited cleanly and its output parsed, so a
   gate on an absence can require that the read answered before it trusts an
   empty result: a throttled API or a missing CRD is not ok?, where get-json
   would have returned the same nil as a failed parse. Under *strict-reads*
   a read that did not answer throws instead of returning {:ok? false}."
  [context & args]
  (apply read-result "kubectl" (str "--context=" context) request-timeout
         "get" (concat args ["--output=json"])))

(defn get-answer
  "The raw result {:exit :out :err} of `kubectl get` with args against
   context, bounded by the request timeout and served from *read-cache* when
   it is bound. Ignores *strict-reads* and interprets nothing: it is the
   collection half of gumshoe.reads, whose pure classification decides what
   the result proves."
  [context & args]
  (execute-read (into ["kubectl" (str "--context=" context) request-timeout "get"] args)))

(defn get-all
  "Every object of type on context across all namespaces, as get-json
   returns it."
  [context type]
  (get-json context type "--all-namespaces"))

(defn- not-found?
  "Whether kubectl's stderr err says the object was not found."
  [err]
  (boolean (re-find #"\(NotFound\)" (str err))))

(defn- discovery-documents
  "The parsed discovery documents of the results, or nil unless every one of
   them exited cleanly and parsed: a version that did not answer may be the
   one serving the type."
  [results]
  (let [docs (map #(when (zero? (:exit %)) (parse-json (:out %))) results)]
    (when (and (seq results) (every? map? docs))
      docs)))

(defn unserved-in-discovery?
  "Pure: whether discovery answered in full that a resource type is not
   served. group-result is the `kubectl get --raw /apis/<group>` result, or
   nil for the core group; version-results are the results of reading each
   version's resource list (`/apis/<group>/<version>`, or `/api/v1` for the
   core group). A group the API server answers NotFound for is not served.
   A group it lists is judged by its versions' resource lists, and only when
   every one of them answered: an aggregated API whose server is down still
   has its group listed by the kube-apiserver, while its versions answer 503.
   Anything else - a failed read, a type a version lists after all - is not
   a confirmed absence. A version lists the type when any name kubectl
   resolves a type by matches it, case aside: its plural, its singular
   name, a short name or its Kind."
  [plural group-result version-results]
  (cond
    (and group-result (not (zero? (:exit group-result)))) (not-found? (:err group-result))
    :else (boolean
           (when-let [docs (discovery-documents version-results)]
             (let [wanted (str/lower-case (str plural))
                   names (fn [{:keys [name singularName shortNames kind]}]
                           (map #(str/lower-case (str %))
                                (remove nil? (concat [name singularName kind] shortNames))))]
               (not-any? #(some #{wanted} (names %)) (mapcat :resources docs)))))))

(defn- raw-result
  "The result of reading the API path on context with kubectl get --raw."
  [context path]
  (execute-read ["kubectl" (str "--context=" context) request-timeout "get" "--raw" path]))

(defn type-unserved?
  "Whether the API server's discovery answers in full that type (plural or
   plural.group) is not served. A kubectl get reports a type it finds no
   mapping for as \"doesn't have a resource type\" both when the type is
   not served and when discovery of its group failed and kubectl carried on
   with what it did read, so that message alone never proves an absence.
   A type written as resource.version.group (\"deployments.v1.apps\") is
   never confirmed unserved: its group would be read as \"v1.apps\", which
   no server knows."
  [context type]
  (let [[plural group] (str/split type #"\." 2)]
    (cond
      (and group (re-find #"^v[0-9]+((alpha|beta)[0-9]+)?(\.|$)" group))
      false

      (str/blank? group)
      (unserved-in-discovery? plural nil [(raw-result context "/api/v1")])

      :else
      (let [group-result (raw-result context (str "/apis/" group))
            versions (when (zero? (:exit group-result))
                       (keep :version (:versions (parse-json (:out group-result)))))]
        (unserved-in-discovery? plural group-result
                                (map #(raw-result context (str "/apis/" group "/" %)) versions))))))

(defn get-all-optional
  "Every object of a resource type the cluster may not serve, in every
   namespace: the parsed list, an empty list when the server answered that it
   has no such type and its discovery confirms the type is not served, or nil
   when the read did not answer. A check over a type only some clusters serve
   (a CRD, an aggregated API) can then join the read, so a failed read - a
   failed discovery of the type's group included - is unread while a cluster
   without the type answers that nothing exists."
  [context type]
  (try
    (let [{:keys [ok? doc]} (binding [*strict-reads* true]
                              (get-json-result context type "--all-namespaces"))]
      (cond
        ok? doc
        (type-unserved? context type) {:items []}
        :else nil))
    (catch clojure.lang.ExceptionInfo e
      (when-not (result/unread-exception? e)
        (throw e)))))

(defn read-all
  "{:doc <the parsed list>} of every object of type in every namespace, or
   {:unread <why>} when the read did not answer or the server has no such
   resource type. A book that reports on what the list holds reads through
   here, so a failed read is never taken for an empty cluster."
  [context type]
  (try
    (let [{:keys [ok? doc]} (binding [*strict-reads* true]
                              (get-json-result context type "--all-namespaces"))]
      (if ok?
        {:doc doc}
        {:unread (format "the server has no %s resource" type)}))
    (catch clojure.lang.ExceptionInfo e
      (if (result/unread-exception? e)
        {:unread (ex-message e)}
        (throw e)))))

(defn label-key
  "A label or annotation key as written in the object. kubectl output is read
   with keyword keys, and a prefixed key such as app.kubernetes.io/name is a
   namespaced keyword whose `name` alone drops the prefix, so a keyword's full
   text is used; a string key is kept as it is."
  [k]
  (if (keyword? k) (subs (str k) 1) (str k)))

(defn label-selector
  "labels, a matchLabels map or a Service's spec.selector, as a kubectl
   equality selector: key=value pairs joined by commas, each key with its
   prefix. Label syntax admits no character that needs escaping here."
  [labels]
  (str/join "," (for [[k v] labels] (str (label-key k) "=" v))))

(defn label-selector-matches?
  "Whether a metav1.LabelSelector selects labels. An empty selector selects
   everything and a nil one nothing, as the API defines them."
  [selector labels]
  (boolean
   (when (map? selector)
     ;; label keys parse to keywords on both sides, prefix and all, so they
     ;; compare as they are
     (and (every? (fn [[k v]] (= v (get labels k))) (:matchLabels selector))
            (every? (fn [{:keys [key operator values]}]
                      (let [present (get labels (keyword key))]
                        (case operator
                          "In" (contains? (set values) present)
                          "NotIn" (not (contains? (set values) present))
                          "Exists" (some? present)
                          "DoesNotExist" (nil? present)
                          false)))
                    (:matchExpressions selector))))))

(defn status-types
  "The plural.group of every CRD that serves a version with a status
   subresource, minus the covered ones. A CRD without status has no
   conditions to read."
  [crds covered]
  (vec (sort (distinct (for [crd (items-of crds)
                             :let [type (name-of crd)]
                             :when (and type (not (contains? covered type)))
                             :when (some #(and (:served %) (contains? (:subresources %) :status))
                                         (-> crd :spec :versions))]
                         type)))))

(defn custom-resources
  "Every object of the status-carrying CRDs not in covered as a list document
   {:items [..] :unread [..]}, or nil when the CRDs cannot be listed. Each
   type is read on its own, so one type the caller may not list leaves the
   others readable; the types whose read did not answer are named under
   :unread, so a reader can tell them from types without objects."
  [context covered]
  (when-let [crds (get-all context "customresourcedefinitions")]
    (let [types (status-types crds covered)
          reads (map vector types (concurrent/map-all #(get-all context %) types))]
      {:items (vec (mapcat (comp :items second) reads))
       :unread (vec (for [[type result] reads :when (nil? result)] type))})))

(defn secret-names
  "The namespace/name of every Secret, or nil when they cannot be listed. Only
   the names are kept: a detective that checks a reference to a Secret needs
   to know it exists, never what it holds."
  [context]
  (let [{:keys [exit out]} (shell/execute "kubectl" (str "--context=" context) request-timeout
                                          "get" "secrets" "--all-namespaces"
                                          "--output=jsonpath={range .items[*]}{.metadata.namespace}/{.metadata.name}{\"\\n\"}{end}")]
    (when (zero? exit)
      (vec (remove str/blank? (str/split-lines (str out)))))))

(defn parse-helm-listing
  "Reads the tab-separated lines of helm-releases into maps, one per release
   revision."
  [text]
  (vec (for [line (str/split-lines (str text))
             :let [[namespace release status version modified created created-at] (str/split line #"\t" -1)]
             :when (and (seq namespace) (seq release) (seq status))]
         {:namespace namespace :release release :status status
          :version (some-> version not-empty parse-long)
          :modified-at (some-> modified not-empty parse-long)
          :created-at (some-> created not-empty parse-long)
          :creation-timestamp (not-empty created-at)})))

(def ^:private helm-listing-jsonpath
  (str "--output=jsonpath={range .items[*]}"
       "{.metadata.namespace}{\"\\t\"}{.metadata.labels.name}{\"\\t\"}"
       "{.metadata.labels.status}{\"\\t\"}{.metadata.labels.version}{\"\\t\"}"
       "{.metadata.labels.modifiedAt}{\"\\t\"}{.metadata.labels.createdAt}{\"\\t\"}"
       "{.metadata.creationTimestamp}{\"\\n\"}{end}"))

(defn helm-releases
  "Every revision Helm stores as a Secret, read from its labels, or nil when
   they cannot be listed; under *strict-reads* a listing that did not answer
   throws instead. The jsonpath selects metadata only, so the release
   payload (rendered manifests and values, which may hold credentials) never
   reaches gumshoe.

   With a namespace, only the revisions stored in that namespace are listed;
   with a release too, only that release's, selected by Helm's name label on
   the server. A book that knows where a release is stored reads that way: the
   API server sends back a handful of Secrets instead of every revision on the
   cluster, and the read needs list rights on Secrets in that one namespace
   only."
  ([context]
   (helm-releases context nil nil))
  ([context namespace]
   (helm-releases context namespace nil))
  ([context namespace release]
   (let [{:keys [exit out err]} (shell/execute "kubectl" (str "--context=" context) request-timeout
                                               "get" "secrets"
                                               (if namespace (str "--namespace=" namespace) "--all-namespaces")
                                               (str "--selector=owner=helm" (when release (str ",name=" release)))
                                               "--field-selector=type=helm.sh/release.v1"
                                               helm-listing-jsonpath)]
     (when (and *strict-reads* (not (zero? exit)))
       (throw (did-not-answer exit err)))
     (when (zero? exit)
       (parse-helm-listing out)))))

(defn parse-tls-listing
  "Reads the tab-separated lines of tls-secrets into maps."
  [text]
  (vec (for [line (str/split-lines (str text))
             :let [[namespace name certificate-name crt] (str/split line #"\t" -1)]
             :when (and (seq namespace) (seq name))]
         {:namespace namespace :name name
          :certificate-name (not-empty certificate-name)
          :crt (not-empty crt)})))

(defn tls-secrets
  "Every Secret of type kubernetes.io/tls with its certificate and the
   cert-manager Certificate that manages it, or nil when they cannot be
   listed. The jsonpath selects tls.crt only, so the private key never
   reaches gumshoe."
  [context]
  (let [{:keys [exit out]} (shell/execute "kubectl" (str "--context=" context) request-timeout
                                          "get" "secrets" "--all-namespaces"
                                          "--field-selector=type=kubernetes.io/tls"
                                          (str "--output=jsonpath={range .items[*]}"
                                               "{.metadata.namespace}{\"\\t\"}{.metadata.name}{\"\\t\"}"
                                               "{.metadata.annotations.cert-manager\\.io/certificate-name}{\"\\t\"}"
                                               "{.data.tls\\.crt}{\"\\n\"}{end}"))]
    (when (zero? exit)
      (parse-tls-listing out))))

(defn get-raw
  "Reads a raw API path, parsed as JSON. Needed for data the resource API does
   not carry - kubelet's per-node stats among it. A failed call parses to nil,
   like every other read here."
  [context path]
  (parse-json (shell/stdout-of "kubectl" (str "--context=" context) request-timeout
                          "get" "--raw" path)))

(defn raw-text
  "Reads a raw API path as text, or nil when the call fails - the apiserver's
   /metrics among them, which is not JSON."
  [context path]
  (let [{:keys [exit out]} (shell/execute "kubectl" (str "--context=" context) request-timeout
                                          "get" "--raw" path)]
    (when (zero? exit) out)))

(defn node-stats-summary
  "One node's kubelet stats summary, which reports per-pod volume consumption.
   A pod whose containers are not running has been observed to be absent from
   it, so a caller must treat a missing pod as unknown rather than as idle."
  [context node]
  (get-raw context (format "/api/v1/nodes/%s/proxy/stats/summary" node)))

(defn container-logs
  "The tail of one container's log as {:read? bool :log string}. A log that
   could not be read is not an empty log, and the caller must be able to tell
   them apart, so the exit code is reported rather than swallowed."
  [context namespace pod container lines]
  (let [result (shell/execute "kubectl" (str "--context=" context)
                              (str "--namespace=" namespace) request-timeout
                              "logs" pod (str "--container=" container)
                              (str "--tail=" lines))]
    {:read? (zero? (:exit result))
     :log (str (:out result))}))

(defn get-selected
  "Every resource of a type matching a label selector, in every namespace."
  [context type selector]
  (get-json context type "--all-namespaces" (str "--selector=" selector)))

(defn get-namespaced-selected
  "Every resource of a type matching a label selector within one namespace. A
   read that only concerns one namespace asks for that namespace, so a user
   whose RBAC is a RoleBinding there can answer it where a cluster-scope list
   is refused."
  [context namespace type selector]
  (get-json context type (str "--namespace=" namespace) (str "--selector=" selector)))

(defn get-cluster-resource
  "The cluster-scoped object of type named name on context, as get-json
   returns it."
  [context type name]
  (get-json context type name))

(defn get-namespaced-resource
  "The object of type named name in namespace on context, as read-json
   returns it."
  [context namespace type name]
  (read-json "kubectl" (str "--context=" context) (str "--namespace=" namespace) request-timeout
             "get" type name "--output=json"))

(defn presence
  "Whether the object a ref {:type :namespace :name} names exists, read
   strictly: :present, :absent when the read answered and found no such
   object, or :unread when it did not answer, which the plain getters report
   as the same nil as NotFound. namespace is nil for a cluster-scoped type."
  [context {:keys [type namespace name]}]
  (let [{:keys [exit out]} (apply shell/execute "kubectl" (str "--context=" context) request-timeout
                                  (concat (when namespace [(str "--namespace=" namespace)])
                                          ["get" type name "--ignore-not-found" "--output=name"]))]
    (cond
      (not (zero? exit)) :unread
      (str/blank? out) :absent
      :else :present)))

(defn confirmed-gone?
  "True ONLY when a read answered and found no such object - the fail-safe way
   to verify a deletion. A failed or unreachable read returns false, where the
   plain getters return the same nil for a failure as for NotFound. namespace
   is nil for a cluster-scoped type. For several named objects at once,
   gumshoe.reads/all-gone?."
  [context namespace type name]
  (= :absent (presence context {:type type :namespace namespace :name name})))

(defn namespace-objects
  "Every object left in `namespace`, read across each namespaced type the
   cluster lists: {:ok? true :objects [\"<kind>/<name>\" ..]} when discovery
   and the listing both answered in full, else {:ok? false :reason <why>}.
   kubectl api-resources exits non-zero while still printing the groups it
   did read when one aggregated API is unavailable; that counts as unread,
   because the unavailable API may serve exactly the objects in question.
   Ignores *strict-reads*: the caller judges :ok? itself."
  [context namespace]
  (let [discovery (shell/execute "kubectl" (str "--context=" context) request-timeout
                                 "api-resources" "--namespaced=true" "--verbs=list" "--output=name")
        types (remove str/blank? (map str/trim (str/split-lines (str (:out discovery)))))
        failure (fn [what {:keys [exit err]}]
                  (format "%s did not answer: %s" what
                          (or (not-empty (str/trim (str err))) (str "exit " exit))))]
    (cond
      (not (zero? (:exit discovery)))
      {:ok? false :reason (failure "the discovery of namespaced types" discovery)}

      (empty? types)
      {:ok? false :reason "the discovery of namespaced types listed none"}

      :else
      (let [listing (shell/execute "kubectl" (str "--context=" context) (str "--namespace=" namespace)
                                   request-timeout "get" (str/join "," types) "--output=name")]
        (if (zero? (:exit listing))
          {:ok? true :objects (vec (remove str/blank? (map str/trim (str/split-lines (str (:out listing))))))}
          {:ok? false :reason (failure (str "the listing of namespace " namespace) listing)})))))

(defn pods-on-node
  "Every pod scheduled to node on context, as get-json returns it."
  [context node]
  (get-json context "pods" "--all-namespaces" (str "--field-selector=spec.nodeName=" node)))

(defn get-namespaced
  "Every resource of a type within one namespace."
  [context namespace type]
  (read-json "kubectl" (str "--context=" context) (str "--namespace=" namespace) request-timeout
             "get" type "--output=json"))

(defn get-namespaced-result
  "Like get-namespaced, but returns {:ok? <did the read succeed> :items <seq>}.
   The plain reads collapse any failure - a throttled API, a network blip, an
   absent CRD - into the same empty result as 'genuinely nothing there', which is
   exactly what you must NOT do when gating on an ABSENCE (a transient failure
   then reads as 'absent' and the gate opens). This keeps the exit status, so a
   caller can require that the read actually answered before trusting an empty.
   args are further arguments of `kubectl get`, such as `--selector=app=web`
   or `--field-selector=status.phase=Running`."
  [context namespace type & args]
  (let [{:keys [ok? doc]} (apply get-json-result context type (str "--namespace=" namespace) args)]
    {:ok? ok? :items (items-of doc)}))

(defn confirmed-absent?
  "True ONLY when a namespaced read succeeds AND no item matches `pred` - the
   fail-safe way to gate on an absence. A failed or unreachable read returns false
   (not confirmed), so a gate built on it stays closed on uncertainty instead of
   treating 'could not read' as 'absent' and acting. Use this instead of
   (not (some pred (get-namespaced ...))) whenever proceeding on an absence would
   be destructive. For a list of named objects, gumshoe.reads/all-gone?."
  [context namespace type pred]
  (let [{:keys [ok? items]} (get-namespaced-result context namespace type)]
    (and ok? (not-any? pred items))))

(defn container-statuses
  "Every container status of a pod: the init containers first, among them
   restartable ones (native sidecars), then the app containers. A failing
   init container keeps a pod from starting, and a failing sidecar runs
   beside the app, so a check on containers reads both."
  [pod]
  (concat (-> pod :status :initContainerStatuses) (-> pod :status :containerStatuses)))

(defn container-names
  "The names of the containers of pod, init containers left out."
  [pod]
  (mapv :name (-> pod :spec :containers)))

(defn exec-stdout
  "Runs a command in a pod's container and returns its stdout (empty when the
   command is absent or the exec fails - gumshoe.shell never throws)."
  [context namespace pod container command]
  (apply shell/stdout-of "kubectl" (str "--context=" context) (str "--namespace=" namespace) request-timeout
         "exec" pod "-c" container "--" command))

(defn exec-answer
  "The trimmed stdout of a command run in a pod's container, or nil unless it
   exited 0. A command the container lacks, a failed exec and a command that
   failed after printing part of its output are all unanswered, where
   exec-stdout returns whatever reached stdout."
  [context namespace pod container command]
  (let [{:keys [exit out]} (apply shell/execute "kubectl" (str "--context=" context)
                                  (str "--namespace=" namespace) request-timeout
                                  "exec" pod "-c" container "--" command)]
    (when (= 0 exit)
      (str/trim (str out)))))

(defn merge-patch-args
  "The kubectl arguments after --context that merge-patch a namespaced
   resource with patch, a map encoded as JSON. patch! runs them, and an effect
   plan hands them to gumshoe.effect/kubectl, so a planned patch and a direct
   one run the same command."
  [namespace type name patch]
  [(str "--namespace=" namespace) "patch" type name "--type=merge"
   (str "--patch=" (briko-json/write-string patch))])

(defn patch!
  "Merge-patches a resource. Returns the full process map."
  [context namespace type name patch]
  (apply shell/execute "kubectl" (str "--context=" context) (merge-patch-args namespace type name patch)))

(def ^:private probe-timeout-ms
  "How long a check of a local port waits for the connection. A port on
  127.0.0.1 accepts or refuses at once; the bound covers a listener that
  takes the connection into its backlog and never answers."
  1000)

(defn- port-open?
  "Whether a connection to port on 127.0.0.1 opens within
  `probe-timeout-ms`. `opts` may give the briko.net :ports, for tests."
  ([port] (port-open? port nil))
  ([port opts]
   (net/accepts? port (merge {:timeout-ms probe-timeout-ms} (select-keys opts [:ports])))))

(defn bind-failure
  "Why a bind to port failed, from the BindException's message: :in-use when
   something holds the port, :permission-denied when this user may not bind
   it, or :other (briko.net/bind-failure). The JDK tells EADDRINUSE, EACCES
   and EADDRNOTAVAIL apart only by the message, whose wording differs
   between the JVM and babashka's native image; a message naming neither
   cause on a port below 1024 counts as denied."
  [port message]
  (net/bind-failure port message))

(defn- port-bindable?
  "Whether this process could bind port on 127.0.0.1 right now. A program
   holding the port without accepting connections is caught here, where a
   connection attempt would miss it. Only a bind that failed because the
   address is in use means the port is held. A bind refused for permission
   throws ex-info with :reason :permission-denied, and any other failure is
   thrown as briko.net's ::net/bind-failed refusal, its exception as the
   cause, so neither is reported as an occupied port. `opts` may give the
   briko.net :ports, for tests."
  ([port] (port-bindable? port nil))
  ([port opts]
   (case (net/bindable port (select-keys opts [:ports]))
     :free true
     :in-use false
     :permission-denied (throw (ex-info (str "permission denied for port " port)
                                        {:reason :permission-denied :port port})))))

(defn valid-local-port?
  "Whether port can be a local port to forward to: 1 to 65535. Port 0 asks
   the kernel for any port, which kubectl would choose and report on its
   own, so it is refused as well; leaving --port out picks a free port."
  [port]
  (and (int? port) (<= 1 port 65535)))

(defn local-port-message
  "The refusal for a local port outside 1-65535."
  [port]
  (format "--port must be between 1 and 65535, got %s - leave it out to use a free port" (pr-str port)))

(def local-port-spec
  "The spec of the --port option of a book that forwards a service to a
   local port, refusing a port outside 1-65535 as the arguments are parsed."
  {:desc "The local port used for the port-forward (1-65535) - a free port when omitted"
   :alias :p
   :coerce :long
   :validate {:pred valid-local-port?
              :ex-msg (fn [{:keys [value]}] (local-port-message value))}})

(defn local-port-taken?
  "Whether anything holds port on 127.0.0.1: a listener or a bind. `opts`
   may give the briko.net :ports, for tests."
  ([port] (local-port-taken? port nil))
  ([port opts]
   (or (port-open? port opts) (not (port-bindable? port opts)))))

(defn local-port-problem
  "Why with-port-forward may not use port, or nil: a port outside 1-65535,
   one something already holds, one this user may not bind, or a check that
   failed for another reason, named by its cause. `opts` may give the
   briko.net :ports, for tests."
  ([port] (local-port-problem port nil))
  ([port opts]
   (if-not (valid-local-port? port)
     (local-port-message port)
     (try
       (when (local-port-taken? port opts)
         (format "local port %d is already in use - pick another with --port" port))
       (catch Exception e
         (if (= :permission-denied (:reason (ex-data e)))
           (format "permission denied for port %d - this user may not bind it (ports below 1024 usually need root); pick another with --port" port)
           (let [cause (or (ex-cause e) e)]
             (format "local port %d could not be checked: %s" port (or (ex-message cause) (str cause))))))))))

(defn free-local-port
  "A port on 127.0.0.1 nothing holds right now, chosen by the kernel from the
   ephemeral range (briko.net/free-port). Another program can take it before
   kubectl binds it; with-port-forward then refuses instead of running
   against that program, because kubectl never reports it as forwarded.
   `opts` may give the briko.net :ports, for tests."
  ([] (free-local-port nil))
  ([opts]
   (net/free-port (select-keys opts [:ports]))))

(defn local-port-or-free
  "The local port an operator asked for, or a free one when they asked for
   none, so concurrent books never share a default port."
  [port]
  (or port (free-local-port)))

(defn forwarded-port
  "The local port a line of kubectl port-forward's output reports as bound on
   127.0.0.1, or nil. kubectl prints the line only once its listener is bound,
   and binds 127.0.0.1 and ::1 separately: when 127.0.0.1 is taken by another
   program it still forwards ::1 and prints only the ::1 line."
  [line]
  (some-> (re-find #"^Forwarding from 127\.0\.0\.1:(\d+) -> " (str line)) second parse-long))

(defn forwarded-line-pattern
  "The line kubectl port-forward prints once its listener on 127.0.0.1:port
   is bound, as a regex for briko.process/wait-ready."
  [port]
  (re-pattern (str "^Forwarding from 127\\.0\\.0\\.1:" port " ")))

(def ^:dynamic *port-forward*
  "The briko.process handle of the kubectl port-forward with-port-forward
   runs f under, so a step inside f can check that the forward it talks
   through is still ours."
  nil)

(defn port-forward-alive?
  "Whether the port-forward f runs under is still running. Once it exits, the
   local port is free for any program to take, so a later request to it may
   reach somebody else's service. False outside with-port-forward."
  []
  (boolean (some-> *port-forward* briko/alive?)))

(defn- last-newline
  "The index of the last newline among the first n bytes of bs, or -1."
  ^long [^bytes bs ^long n]
  (loop [i (dec n)]
    (cond (neg? i) -1
          (= 10 (aget bs i)) i
          :else (recur (dec i)))))

(defn- echo-lines!
  "Copies what is written to the file at path to our stderr, from a daemon
   thread, a whole line at a time, until stop is delivered, and then
   whatever is left, a last line without newline included. Returns the
   thread. Our stdout carries the book's result (--output json), so
   kubectl's per-connection chatter goes to stderr while it arrives."
  [path stop]
  (let [echo! (fn [^bytes bs n]
                (when (pos? (long n))
                  (binding [*out* *err*]
                    (print (String. bs 0 (int n) java.nio.charset.StandardCharsets/UTF_8))
                    (flush))))]
    (doto (Thread.
           ^Runnable
           (fn []
             (try
               (with-open [in (java.io.FileInputStream. (str path))]
                 (let [buffer (byte-array 8192)
                       pending (java.io.ByteArrayOutputStream.)]
                   (loop []
                     ;; stop is read before the file, so every byte written
                     ;; before it was delivered is read before the loop ends
                     (let [stopping? (realized? stop)
                           n (.read in buffer)]
                       (cond
                         (pos? n)
                         (do (.write pending buffer 0 n)
                             (let [bs (.toByteArray pending)
                                   end (inc (last-newline bs (alength bs)))]
                               (echo! bs end)
                               (.reset pending)
                               (.write pending bs (int end) (int (- (alength bs) end))))
                             (recur))

                         stopping?
                         (let [bs (.toByteArray pending)]
                           (echo! bs (alength bs))
                           (when (and (pos? (alength bs)) (not= 10 (aget bs (dec (alength bs)))))
                             (binding [*out* *err*] (println) (flush))))

                         :else
                         (do (deref stop 100 nil)
                             (recur)))))))
               (catch Exception _ nil))))
      (.setDaemon true)
      (.start))))

(def ^:dynamic *forward-start-ms*
  "How long kubectl port-forward may take to report its listener bound."
  30000)

(def ^:dynamic *forward-exit-ms*
  "How long a stopped kubectl port-forward may take to exit and release its
   local port before the port counts as still held by that forward."
  10000)

(defonce ^:private lingering-forwards
  ;; local port -> the handle of our kubectl port-forward that was closed
  ;; but was still alive *forward-exit-ms* later, so a later forward on the
  ;; same port can tell our own leftover apart from another program.
  (atom {}))

(defn- exited-within?
  "Whether forward is no longer alive, waiting at most ms for it."
  [forward ms]
  (let [deadline (+ (System/nanoTime) (* 1000000 (long ms)))]
    (loop []
      (cond
        (not (briko/alive? forward)) true
        (<= deadline (System/nanoTime)) false
        :else (do (Thread/sleep 50) (recur))))))

(defn- stop-forward!
  "Closes forward, which kills kubectl, its descendants and every holder of
   its output, and waits for it to exit, so the next forward on local-port
   can bind it at once: kubectl releases the port only when it exits. A
   forward still alive *forward-exit-ms* later is remembered as holding
   local-port."
  [forward resource local-port]
  (briko/close forward)
  (if (exited-within? forward *forward-exit-ms*)
    (swap! lingering-forwards (fn [m] (if (identical? forward (get m local-port)) (dissoc m local-port) m)))
    (do (swap! lingering-forwards assoc local-port forward)
        (stdout/error (format (str "kubectl port-forward to %s did not exit within %d seconds of being stopped;"
                                   " local port %d is still held by our own forward")
                              resource (quot *forward-exit-ms* 1000) local-port)))))

(defn- own-forward-problem
  "Why local-port cannot be used yet because our own earlier forward still
   holds it, or nil. That forward gets another *forward-exit-ms* to exit."
  [local-port]
  (when-let [forward (get @lingering-forwards local-port)]
    (if (exited-within? forward *forward-exit-ms*)
      (do (swap! lingering-forwards dissoc local-port)
          nil)
      (format (str "local port %d is still held by our own earlier kubectl port-forward, which has not exited"
                   " since it was stopped - leave --port out to use a free port")
              local-port))))

(defn- await-forward
  "Waits until forward reported local-port bound on 127.0.0.1 and the port
   accepts, within *forward-start-ms*. Returns :ready, :exited when kubectl
   exited first, or :timeout."
  [forward local-port]
  (let [deadline (+ (System/currentTimeMillis) *forward-start-ms*)]
    (try
      (briko/wait-ready forward {:pattern (forwarded-line-pattern local-port)
                                 :timeout-ms *forward-start-ms*
                                 :close-on-refusal? false})
      (loop []
        (cond
          (not (briko/alive? forward)) :exited
          (port-open? local-port) (if (briko/alive? forward) :ready :exited)
          (> (System/currentTimeMillis) deadline) :timeout
          :else (do (Thread/sleep 100) (recur))))
      (catch clojure.lang.ExceptionInfo e
        (case (:type (ex-data e))
          :briko.process/exited-before-ready :exited
          :briko.process/ready-timeout :timeout
          (throw e))))))

(defn- run-on-forward
  "Runs f on a started forward once it is ready, or reports why it never
   was. Returns f's result, or false."
  [forward resource local-port f]
  (case (await-forward forward local-port)
    :exited
    (do (stdout/error (format "kubectl port-forward to %s exited before the port opened" resource))
        false)

    :timeout
    (do (stdout/error (format "port-forward to %s did not report 127.0.0.1:%d bound within %d seconds"
                              resource local-port (quot *forward-start-ms* 1000)))
        false)

    :ready
    (let [result (binding [*port-forward* forward] (f))]
      (if (briko/alive? forward)
        result
        (do (stdout/error (format (str "kubectl port-forward to %s exited while it was in use;"
                                       " what went through local port %d afterwards may have reached another program")
                                  resource local-port))
            false)))))

(defn- forward-and-run
  "with-port-forward once local-port passed its checks. kubectl's stdout
   goes to a private file, echoed to our stderr while it grows; its stderr
   is inherited, and the directory holding the file is removed when f is
   done or the JVM exits. briko.process stops the forward when the JVM
   shuts down, also on SIGTERM, before the finally below could."
  [context namespace resource local-port remote-port f]
  (bfs/with-private-temp-dir
    {:prefix "gumshoe-forward-"}
    (fn [dir]
      (let [out (str (fs/path dir "out"))
            forward (try
                      (shell/start-alongside ["kubectl" (str "--context=" context) (str "--namespace=" namespace)
                                              "port-forward" resource
                                              (str local-port ":" remote-port)]
                                             {:inherit-err? true :out {:file out}})
                      (catch Exception e
                        {:failure (or (ex-message e) (str e))}))]
        (if-not (:launched? forward)
          (do (stdout/error (format "could not start kubectl port-forward: %s"
                                    (or (:failure forward) (str/trim (str (:err (briko/output forward)))))))
              false)
          (let [stop-echo (promise)
                ^Thread echo (echo-lines! out stop-echo)]
            (try
              (run-on-forward forward resource local-port f)
              (finally
                (stop-forward! forward resource local-port)
                (deliver stop-echo true)
                (.join echo 1000)))))))))

(defn with-port-forward
  "Runs f while the service's remote-port is forwarded to local-port, then
   tears the forward down no matter what f does. f runs only against our own
   forward: a local-port outside 1-65535 or already taken is refused before
   kubectl starts, f
   starts only once kubectl itself reported 127.0.0.1:local-port bound and is
   still running, and a forward that exited while f ran turns f's result into
   a failure, since its port may by then belong to another program. A step
   inside f that talks to the port repeatedly checks port-forward-alive?.
   The forward has exited and released local-port when with-port-forward
   returns, so the next call may reuse the port; one that does not exit
   within *forward-exit-ms* is reported, and a later call on its port is
   refused as held by our own forward.

   The forward goes to :service, through whichever pod kubectl picks behind
   it, or to the one :pod when that is given."
  [{:keys [context namespace service pod local-port remote-port]} f]
  (let [resource (if pod (str "pod/" pod) (str "service/" service))]
    (cond
      (nil? remote-port)
      (do (stdout/error (format "%s has no resolvable port to forward" resource)) false)

      (nil? local-port)
      (do (stdout/error "no local port to forward to - pass one with --port") false)

      :else
      (if-let [problem (or (when (valid-local-port? local-port) (own-forward-problem local-port))
                           (local-port-problem local-port))]
        (do (stdout/error problem) false)
        (forward-and-run context namespace resource local-port remote-port f)))))

(defn unused-pvc-candidates
  "Namespace/name of every PersistentVolumeClaim no pod refers to. Throws
   when the pods could not be read: without them every claim would look
   unused. Pods are not the only holders of a claim (a StatefulSet scaled to
   0, a CronJob between runs, an owner), so a book that offers claims for
   deletion uses gumshoe.claims/unused-candidates instead."
  [context]
  (let [pods (get-json-result context "pods" "--all-namespaces")
        pvcs (get-json-result context "persistentvolumeclaims" "--all-namespaces")]
    (when-not (and (:ok? pods) (:ok? pvcs))
      (throw (ex-info (str "could not read the pods and PersistentVolumeClaims of the cluster;"
                           " refusing to call any claim unused")
                      {:pods-read? (:ok? pods) :pvcs-read? (:ok? pvcs)})))
    (unused-pvcs (:doc pvcs) (:doc pods))))

(defn pvc-unused?
  "True only when the pods of `namespace` were read and none refers to the
   claim `name`. Before deleting a claim, judge it with
   gumshoe.cleanup/claim-refusal, which also asks the workloads and owners
   that keep it."
  [context namespace name]
  (confirmed-absent? context namespace "pods"
                     #(contains? (claimed-pvcs {:items [%]}) (format "%s/%s" namespace name))))
