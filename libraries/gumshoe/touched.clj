;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns gumshoe.touched
  "The objects an effect plan touches, read from the effects' own
   arguments, and the confirmation lines derived from them.

   gumshoe.mutation lists what `lines` derives from a change's plan in its
   confirmation, so the operator decides on the objects the effect will act
   on rather than on a list written beside it, and gumshoe.testing.plan
   compares a hand-written list with the same objects.

   Objects are identified as {:type :namespace :name} refs.

   What each effect touches:
     [:kubectl ctx & args]   the objects its arguments name: TYPE NAME..,
                             TYPE/NAME.., the nodes of cordon, uncordon,
                             drain and taint, the NAME of create TYPE NAME,
                             the pod of exec, attach, port-forward and logs,
                             the object of a --raw API path; the namespace
                             from -n/--namespace. key=value and key- of
                             annotate, label, taint and set are arguments,
                             not objects.
     [:kubectl-stdin ctx stdin & args]
                             the objects of the manifest on stdin (JSON or
                             YAML, several documents, a List's items), by
                             kind, metadata.namespace (else -n) and
                             metadata.name; with --raw, the API path.
     [:kubectl-plugin ctx \"cnpg\" verb ..], [:cmd \"kubectl-cnpg\" verb ..]
                             the CloudNativePG cluster promote, restart,
                             reload, destroy, hibernate, fencing and
                             maintenance name, as clusters.postgresql.cnpg.io.
     [:cmd \"flux\" verb ..]   the object reconcile, suspend and resume name
                             (TYPE NAME, or source TYPE NAME).
     [:cmd \"helm\" verb ..]   the release rollback, uninstall, upgrade and
                             install name, as type helm-release.
     [:cmd \"cmctl\" \"renew\" ..]
                             the certificates it names.
     [:ssh connection ..]    the host, as {:type \"host\" :name <host>}.
     [:note ..]              nothing.
     [op & args]             for an effect type registered with :touches
                             (gumshoe.effect/register-effect-type!), the
                             refs its :touches returns for args; [] for
                             one acting on no cluster object.
   Anything else is unidentified: another plugin or command, an effect
   type registered without :touches, a call selecting by -l,
   --field-selector, --all or -A, reading a file with -f, naming several
   types at once, or creating an object by generateName. A caller's
   touches, (fn [effect] -> refs or nil), names what an effect touches
   before these rules are tried: refs, [] for an effect that touches no
   cluster object, nil to fall back to them.


   `lines` renders a plan as the confirmation shows it: one line per
   object, `<verb> <type> <namespace>/<name>`, each line once, in plan
   order. An effect whose objects cannot be told, or one that acts on no
   cluster object, is shown as its effect/describe line rather than left
   out, and a :note, which changes nothing, adds no line."
  (:require [clj-yaml.core :as yaml]
            [clojure.string :as str]
            [gumshoe.effect :as effect]
            [gumshoe.json :as json]))

(def ^:private valued-flags
  "kubectl flags that take the next argument as their value when written
   without =."
  #{"-n" "--namespace" "-p" "--patch" "--type" "-l" "--selector" "-f" "--filename"
    "-o" "--output" "-c" "--container" "--field-manager" "--subresource" "--replicas"
    "--grace-period" "--timeout" "--from" "--raw" "--context" "--as" "-k" "--kustomize"
    "--field-selector" "--overrides" "--image" "--restart" "--cascade" "--patch-file"
    "--current-replicas" "--resource-version" "--pod-running-timeout" "--for"})

(def ^:private selecting-flags
  "Flags that make a kubectl call act on a set no argument names."
  #{"-l" "--selector" "--field-selector" "--all" "-A" "--all-namespaces" "-k" "--kustomize"})


(defn parse-kubectl-args
  "Pure: kubectl arguments as {:positionals [..] :flags {name value}}; a
   flag without a value maps to true. Parsing stops at --, after which the
   arguments belong to the command exec runs."
  [args]
  (loop [[arg & more :as args] (map str args) positionals [] flags {}]
    (cond
      (empty? args) {:positionals positionals :flags flags}
      (= "--" arg) {:positionals positionals :flags flags}
      (and (str/starts-with? arg "-") (not= "-" arg))
      (let [[k v] (str/split arg #"=" 2)]
        (cond
          v (recur more positionals (assoc flags k v))
          (and (contains? valued-flags k) (seq more)) (recur (rest more) positionals (assoc flags k (first more)))
          :else (recur more positionals (assoc flags k true))))
      :else (recur more (conj positionals arg) flags))))

(defn- argument?
  "Whether a positional is an argument of annotate, label, taint or set -
   key=value, key:Effect, key- - and not an object."
  [s]
  (or (str/includes? s "=") (str/includes? s ":") (str/ends-with? s "-")))

(defn- slashed
  "TYPE/NAME as a ref, or nil."
  [s namespace]
  (let [[type name] (str/split s #"/" 2)]
    (when (and (seq type) (seq name) (not (str/includes? name "/")))
      {:type type :namespace namespace :name name})))

(defn raw-path-ref
  "Pure: the object a Kubernetes API path names, or nil:
   /api/v1/namespaces/web, /api/v1/namespaces/web/pods/p,
   /apis/apps/v1/namespaces/web/deployments/d/scale, /api/v1/nodes/n1."
  [path]
  (let [segments (vec (remove str/blank? (str/split (first (str/split (str path) #"\?" 2)) #"/")))
        rest-of (cond
                  (= "api" (first segments)) (subvec segments (min 2 (count segments)))
                  (= "apis" (first segments)) (subvec segments (min 3 (count segments)))
                  :else nil)]
    (when rest-of
      (let [[a b c d] rest-of]
        (cond
          (and (= "namespaces" a) b c d) {:type c :namespace b :name d}
          (and (= "namespaces" a) b (nil? c)) {:type "namespaces" :namespace nil :name b}
          (and (= "namespaces" a) b c) {:type "namespaces" :namespace nil :name b}
          (and a b (not= "namespaces" a)) {:type a :namespace nil :name b}
          :else nil)))))

(defn- objects-of-verb
  "The refs a kubectl verb's positionals name, or nil when they name none
   this helper can identify."
  [[verb & positionals] namespace]
  (let [names-in (fn [type names]
                   (let [names (remove argument? names)]
                     (when (and (seq names) (not (str/includes? type ",")))
                       (mapv #(or (slashed % namespace) {:type type :namespace namespace :name %}) names))))
        generic (fn [[first-arg & more :as ps]]
                  (cond
                    (empty? ps) nil
                    (str/includes? first-arg "/") (let [refs (map #(slashed % namespace) (remove argument? ps))]
                                                   (when (every? some? refs) (vec refs)))
                    :else (names-in first-arg more)))]
    (case verb
      ("cordon" "uncordon" "drain")
      (when (seq positionals)
        (mapv #(or (slashed % nil) {:type "nodes" :namespace nil :name %}) positionals))
      "taint" (let [[type & more] positionals]
                (if (and type (str/includes? type "/"))
                  (generic positionals)
                  (when type (names-in type more))))
      ("rollout" "set" "certificate") (generic (rest positionals))
      "create" (let [[type & more] positionals
                     more (if (#{"secret"} type) (rest more) more)]
                 (when (and type (first more))
                   [{:type type :namespace namespace :name (first more)}]))
      ("exec" "attach" "port-forward" "logs")
      (when-let [pod (first positionals)]
        [(or (slashed pod namespace) {:type "pods" :namespace namespace :name pod})])
      ("delete" "patch" "annotate" "label" "scale" "edit" "replace" "apply" "expose" "autoscale")
      (generic positionals)
      nil)))

(defn- manifest-documents
  [stdin]
  (let [text (str stdin)]
    (or (try (let [doc (json/parse-strict text json/kubectl-output)] (when (some? doc) [doc]))
             (catch Exception _ nil))
        (try (vec (remove nil? (yaml/parse-string text :load-all true :keywords true)))
             (catch Exception _ nil)))))

(defn manifest-refs
  "Pure: the refs of the objects a manifest holds, each document and each
   item of a List, or nil when one of them has no kind or no
   metadata.name. namespace stands in for an object naming none."
  [stdin namespace]
  (let [objects (mapcat #(if (and (map? %) (str/ends-with? (str (:kind %)) "List") (sequential? (:items %)))
                           (:items %)
                           [%])
                        (manifest-documents stdin))
        refs (for [o objects]
               (when (and (map? o) (seq (str (:kind o))) (seq (str (get-in o [:metadata :name]))))
                 {:type (str (:kind o))
                  :namespace (or (get-in o [:metadata :namespace]) namespace)
                  :name (str (get-in o [:metadata :name]))}))]
    (when (and (seq refs) (every? some? refs)) (vec refs))))

(defn- kubectl-refs
  [args stdin]
  (let [{:keys [positionals flags]} (parse-kubectl-args args)
        namespace (or (get flags "-n") (get flags "--namespace"))
        namespace (when (string? namespace) namespace)
        filename (or (get flags "-f") (get flags "--filename"))
        raw (get flags "--raw")]
    (cond
      (some selecting-flags (keys flags)) nil
      (string? raw) (some-> (raw-path-ref raw) vector)
      (= "-" filename) (when stdin (manifest-refs stdin namespace))
      (some? filename) nil
      :else (objects-of-verb positionals namespace))))

(defn- namespace-flag
  [flags]
  (let [v (or (get flags "-n") (get flags "--namespace"))]
    (when (string? v) v)))

(defn- cnpg-refs
  [[plugin verb & args]]
  (let [{:keys [positionals flags]} (parse-kubectl-args args)
        cluster (case verb
                  ("promote" "restart" "reload" "destroy") (first positionals)
                  ("hibernate" "fencing" "maintenance") (second positionals)
                  nil)]
    (when (and (= "cnpg" plugin) cluster (not (some selecting-flags (keys flags))))
      [{:type "clusters.postgresql.cnpg.io" :namespace (namespace-flag flags) :name cluster}])))

(defn- cmd-refs
  [[program & args]]
  (let [{:keys [positionals flags]} (parse-kubectl-args args)
        namespace (namespace-flag flags)
        [verb & more] positionals]
    (when-not (some selecting-flags (keys flags))
      (case program
        "flux" (when (#{"reconcile" "suspend" "resume"} verb)
                 (let [[type name] (if (= "source" (first more)) (rest more) more)]
                   (when (and type name) [{:type type :namespace namespace :name name}])))
        "helm" (when (and (#{"rollback" "uninstall" "upgrade" "install"} verb) (first more))
                 [{:type "helm-release" :namespace namespace :name (first more)}])
        "kubectl-cnpg" (cnpg-refs (cons "cnpg" args))
        "cmctl" (when (and (= "renew" verb) (seq more))
                  (mapv #(hash-map :type "certificates" :namespace namespace :name %) more))
        nil))))

(defn touched
  "Pure: {:refs [..]} the refs one effect touches, or {:unidentified
   effect} when they cannot be told apart from its arguments (see the
   namespace doc). touches, when given, is asked first."
  ([effect] (touched effect nil))
  ([[op & args :as effect] touches]
   (if-let [given (when touches (touches effect))]
     {:refs (vec given)}
     (let [refs (case op
                  :note []
                  :kubectl (kubectl-refs (rest args) nil)
                  :kubectl-stdin (let [[_ stdin & kargs] args] (kubectl-refs kargs stdin))
                  :kubectl-plugin (cnpg-refs (rest args))
                  :cmd (cmd-refs args)
                  :ssh (when-let [host (:host (first args))] [{:type "host" :namespace nil :name (str host)}])
                  (when-let [registered (:touches (effect/effect-type op))]
                    (some-> (registered (vec args)) vec)))]
       (if (some? refs) {:refs refs} {:unidentified effect})))))

(defn describe-ref
  "<type> <namespace>/<name>, or <type> <name> without a namespace."
  [{:keys [type namespace name]}]
  (if (str/blank? namespace) (str type " " name) (str type " " namespace "/" name)))

(def ^:private declared-verbs
  "The kubectl verbs whose objects a :touches declaration lists, each with
   the verb of gumshoe.touches/verbs it lists them under."
  {"patch" :patch "annotate" :patch "label" :patch "delete" :delete})

(defn declared-verb
  "Pure: the verb of gumshoe.touches/verbs a :touches declaration lists the
   objects of effect under, or nil for an effect it does not describe."
  [[op & args]]
  (when (= :kubectl op)
    (get declared-verbs (first (:positionals (parse-kubectl-args (rest args)))))))

(defn- kubectl-verb
  "The verb of kubectl arguments: the first positional, joined with the
   second for rollout, set and certificate (\"rollout restart\"), or nil."
  [args]
  (let [[verb sub] (:positionals (parse-kubectl-args args))]
    (cond
      (and (#{"rollout" "set" "certificate"} verb) sub) (str verb " " sub)
      :else verb)))

(def ^:private subcommand-programs
  "The programs whose first positional argument is the verb touched reads
   (see cmd-refs), named after it in a confirmation line."
  #{"flux" "helm" "cmctl" "cnpg"})

(defn verb
  "Pure: the verb a confirmation line names for effect: kubectl's verb
   (\"delete\", \"patch\", \"rollout restart\"), a plugin's name and verb
   (\"cnpg promote\"), flux, helm and cmctl with their subcommand (\"flux
   suspend\", \"helm rollback\"), any other program's name, \"ssh\" for
   a command on a host, and the name of a registered effect type; nil for
   an effect it cannot name."
  [[op & args]]
  (case op
    :kubectl (kubectl-verb (rest args))
    :kubectl-stdin (let [[_ _ & kargs] args] (kubectl-verb kargs))
    :kubectl-plugin (let [[_ plugin pverb] args] (str/join " " (remove nil? [plugin pverb])))
    :cmd (let [[program & cargs] args
               program (if (= "kubectl-cnpg" program) "cnpg" program)
               cverb (when (contains? subcommand-programs program)
                       (first (:positionals (parse-kubectl-args cargs))))]
           (str/join " " (remove nil? [program cverb])))
    :ssh "ssh"
    :note nil
    (when (keyword? op) (name op))))

(defn effect-lines
  "Pure: the confirmation lines of one effect: `<verb> <type>
   <namespace>/<name>` per object it touches; its effect/describe line when
   its objects cannot be told, when it acts on no cluster object, or when
   its verb cannot be named; none for a :note. touches names what an
   effect touches before the rules of touched are tried."
  ([effect] (effect-lines effect nil))
  ([[op :as effect] touches]
   (if (= :note op)
     []
     (let [{:keys [refs]} (touched effect touches)
           v (verb effect)]
       (if (and (seq refs) v)
         (mapv #(str v " " (describe-ref %)) refs)
         [(effect/describe effect)])))))

(defn lines
  "Pure: the confirmation lines of plan, an effect plan or one effect
   (effect/as-plan), each line once, in plan order (see effect-lines); []
   for a plan of :notes only, and for nil or anything that is not a plan,
   which gumshoe.flow refuses before the confirmation."
  ([plan] (lines plan nil))
  ([plan touches]
   (into [] (comp (mapcat #(effect-lines % touches)) (distinct))
         (or (effect/as-plan plan) []))))
