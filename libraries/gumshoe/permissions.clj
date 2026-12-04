;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns gumshoe.permissions
  "The kubectl-can-* prerequisites a change's own code implies, read from
   two kinds of evidence: the effect plan it applies and the kubectl reads
   a run performs. A change spec then declares by hand only what no
   static reading can tell, and a spec that grows a read or an effect
   grows its checklist with it.

   From an effect plan, plan-prerequisites reads each effect's verb and
   resource types off its own arguments:

     kubectl patch, annotate, label, scale, set, rollout restart|pause|
     resume|undo, cordon, uncordon, taint    :kubectl-can-patch
     kubectl delete                          :kubectl-can-delete
     kubectl create TYPE|secret|configmap..  :kubectl-can-create
     kubectl replace, edit                   :kubectl-can-update
     kubectl drain                           :kubectl-can-patch nodes and
                                             :kubectl-can-create pods/eviction
     kubectl exec, attach                    :kubectl-can-exec pods
     kubectl get                             :kubectl-can-get
     kubectl create|replace|delete --raw     the verb on the type of the
                                             API path

   A type is the one the call names (TYPE, TYPE/NAME, several joined by
   commas), with the subresource it writes through where the call names
   one: --subresource=status patches TYPE/status, kubectl scale patches
   TYPE/scale. A call that selects by label still names its type, so
   `kubectl delete pods -l app=web` needs delete on pods.

   An effect whose permissions cannot be told from its arguments is
   :underived: kubectl apply, create or replace of a manifest (-f, stdin,
   -k), whose kinds are not the plurals RBAC takes; a plugin (cnpg),
   flux, helm or cmctl call, which make API calls of their own; an effect
   type registered by a plugin; any other kubectl verb. Its permissions
   are what the hand declaration names. An :ssh command, a :note, a
   registered effect type whose :touches returns [] and a command that is
   not one of those programs need no kubectl permission.

   From the reads, read-prerequisites names the type of every `kubectl
   get` among the recorded argvs under :kubectl-can-get, in the spelling
   the read used. `get --raw` (discovery and API paths), `auth can-i` and
   every other verb are not reads of a type.

   join joins derived rows into a declaration: a derived type the
   declaration already covers (see covers?) is left out, so the checklist
   of a spec whose declaration names everything is that declaration, row
   for row. missing names the derived rows a checklist leaves out, and
   exceptions the rows of a declaration no derivation produces: the
   declaration a spec needs once the derived rows are joined in."
  (:require [clojure.string :as str]
            [gumshoe.effect :as effect]
            [gumshoe.touched :as touched]
            [gumshoe.touches :as touches]))

(def derived-keys
  "The kubectl-can-* keys a derivation fills, in checklist order."
  [:kubectl-can-get :kubectl-can-create :kubectl-can-update :kubectl-can-patch
   :kubectl-can-delete :kubectl-can-exec])

(def covering-keys
  "For each derived key, the declared keys that cover it: the key itself
   and, for get, patch and delete, its -if-served variant, which asks the
   same of a cluster serving the type and nothing of one that does not."
  {:kubectl-can-get [:kubectl-can-get :kubectl-can-get-if-served]
   :kubectl-can-create [:kubectl-can-create]
   :kubectl-can-update [:kubectl-can-update]
   :kubectl-can-patch [:kubectl-can-patch :kubectl-can-patch-if-served]
   :kubectl-can-delete [:kubectl-can-delete :kubectl-can-delete-if-served]
   :kubectl-can-exec [:kubectl-can-exec]})

;; --- what one effect needs -----------------------------------------------------------

(def ^:private patching-verbs
  #{"patch" "annotate" "label"})

(def ^:private node-verbs
  #{"cordon" "uncordon" "taint"})

(def ^:private create-kinds
  "The generator subcommands of `kubectl create` and the type each
   creates."
  {"secret" "secrets" "configmap" "configmaps" "namespace" "namespaces"
   "serviceaccount" "serviceaccounts" "job" "jobs" "cronjob" "cronjobs"
   "deployment" "deployments" "service" "services" "role" "roles"
   "rolebinding" "rolebindings" "clusterrole" "clusterroles"
   "clusterrolebinding" "clusterrolebindings" "quota" "resourcequotas"
   "priorityclass" "priorityclasses" "poddisruptionbudget" "poddisruptionbudgets"
   "ingress" "ingresses" "token" "serviceaccounts/token"})

(defn- types-of
  "The resource types one TYPE argument names: TYPE, TYPE/NAME, or several
   joined by commas."
  [arg]
  (vec (for [t (str/split (str arg) #",")
             :let [t (first (str/split t #"/" 2))]
             :when (not (str/blank? t))]
         t)))

(defn- with-subresource
  [types subresource]
  (if (string? subresource) (mapv #(str % "/" subresource) types) types))

(defn- raw-type
  "The resource type of an API path, its subresource included, or nil."
  [path]
  (when-let [{:keys [type name]} (touched/raw-path-ref path)]
    (let [segments (vec (remove str/blank? (str/split (first (str/split (str path) #"\?" 2)) #"/")))
          after (drop-while #(not= name %) (drop-while #(not= type %) segments))
          sub (second after)]
      (if sub (str type "/" sub) type))))

(def ^:private raw-verbs
  {"get" :kubectl-can-get "create" :kubectl-can-create
   "replace" :kubectl-can-update "delete" :kubectl-can-delete})

(defn- rows
  [key types]
  (when (seq types) {:rows (mapv (fn [t] {:key key :type t}) types)}))

(defn- kubectl-permissions
  "{:rows [..]} for kubectl arguments, or nil when they cannot be told."
  [args stdin?]
  (let [{:keys [positionals flags]} (touched/parse-kubectl-args args)
        [verb sub & more] positionals
        raw (get flags "--raw")
        manifest? (or (and stdin? (contains? #{"apply" "create" "replace"} verb))
                      (contains? flags "-f") (contains? flags "--filename")
                      (contains? flags "-k") (contains? flags "--kustomize"))]
    (cond
      (string? raw) (when-let [key (raw-verbs verb)]
                      (some->> (raw-type raw) vector (rows key)))
      manifest? nil
      (patching-verbs verb) (rows :kubectl-can-patch
                                  (with-subresource (types-of sub) (get flags "--subresource")))
      (= "delete" verb) (rows :kubectl-can-delete (types-of sub))
      (= "get" verb) (rows :kubectl-can-get (types-of sub))
      (#{"replace" "edit"} verb) (rows :kubectl-can-update (types-of sub))
      (= "scale" verb) (rows :kubectl-can-patch (with-subresource (types-of sub) "scale"))
      (node-verbs verb) (rows :kubectl-can-patch
                              (if (and sub (str/includes? sub "/")) (types-of sub) ["nodes"]))
      (= "drain" verb) {:rows [{:key :kubectl-can-patch :type "nodes"}
                               {:key :kubectl-can-create :type "pods/eviction"}]}
      (#{"exec" "attach"} verb) {:rows [{:key :kubectl-can-exec :type "pods"}]}
      (and (= "rollout" verb) (#{"restart" "pause" "resume" "undo"} sub))
      (rows :kubectl-can-patch (types-of (first more)))
      (= "set" verb) (rows :kubectl-can-patch (types-of (first more)))
      (= "create" verb) (some->> (create-kinds sub) vector (rows :kubectl-can-create))
      :else nil)))

(def ^:private api-programs
  "The programs an effect may run that call the Kubernetes API themselves,
   so their permissions cannot be told from their arguments."
  #{"kubectl" "kubectl-cnpg" "flux" "helm" "cmctl"})

(defn effect-permissions
  "Pure: the kubectl permissions one effect needs, as {:rows [{:key :type}
   ..]} ([] when it needs none), or {:underived effect} when they cannot
   be told from its arguments (see the namespace doc)."
  [[op & args :as effect]]
  (let [found (case op
                :note {:rows []}
                :ssh {:rows []}
                :kubectl (kubectl-permissions (rest args) false)
                :kubectl-stdin (let [[_ _ & kargs] args] (kubectl-permissions kargs true))
                :kubectl-plugin nil
                :cmd (when-not (contains? api-programs (first args)) {:rows []})
                (when-let [registered (:touches (effect/effect-type op))]
                  (when (= [] (some-> (registered (vec args)) vec))
                    {:rows []})))]
    (or found {:underived effect})))

;; --- prerequisite maps ---------------------------------------------------------------

(defn rows->prerequisites
  "Pure: {:key :type} rows as a prerequisites map, each type once per key
   in the order the rows first name it."
  [rows]
  (reduce (fn [acc {:keys [key type]}]
            (update acc key #(if (some #{type} %) % (conj (or % []) type))))
          {}
          rows))

(defn prerequisite-rows
  "Pure: the kubectl-can-* rows of a prerequisites map, as {:key :type},
   in checklist order (see derived-keys), the -if-served keys after."
  [prerequisites]
  (vec (for [key (concat derived-keys [:kubectl-can-get-if-served :kubectl-can-patch-if-served
                                       :kubectl-can-delete-if-served])
             type (get prerequisites key)]
         {:key key :type (str type)})))

(defn plan-prerequisites
  "Pure: what plan, an effect plan or one effect, needs: {:prerequisites
   <the kubectl-can-* map its effects imply> :underived [the effects whose
   permissions cannot be told, each once, in plan order]}."
  [plan]
  (let [results (map effect-permissions (or (effect/as-plan plan) []))]
    {:prerequisites (rows->prerequisites (mapcat :rows results))
     :underived (vec (distinct (keep :underived results)))}))

(defn read-types
  "Pure: the resource types the `kubectl get` calls among argvs read, each
   once, in the order they are first read. An argv may start with
   \"kubectl\" or with its first argument; one that is not a get of a
   type, or reads --raw, names none."
  [argvs]
  (into []
        (comp (mapcat (fn [argv]
                        (let [args (map str (filter string? (flatten [argv])))
                              args (if (= "kubectl" (first args)) (rest args) args)
                              {:keys [positionals flags]} (touched/parse-kubectl-args args)]
                          (when (and (= "get" (first positionals)) (not (contains? flags "--raw")))
                            (some-> (second positionals) types-of)))))
              (distinct))
        argvs))

(defn read-prerequisites
  "Pure: {:kubectl-can-get [types]} for the kubectl reads among argvs (see
   read-types), or {} when they read nothing."
  [argvs]
  (if-let [types (seq (read-types argvs))] {:kubectl-can-get (vec types)} {}))

;; --- comparing a checklist with what is derived -----------------------------------

(defn- plural-forms
  "The spellings a lower-cased resource name may stand for: itself and the
   plurals Kubernetes derives from a kind's singular (+s, +es, y to ies)."
  [resource]
  (cond-> #{resource (str resource "s") (str resource "es")}
    (str/ends-with? resource "y") (conj (str (subs resource 0 (dec (count resource))) "ies"))))

(defn- type-parts
  [type]
  (let [[resource sub] (str/split (str type) #"/" 2)
        [resource group] (str/split resource #"\." 2)]
    [(str/lower-case resource) group sub]))

(defn same-resource?
  "Pure: whether two resource types name one type as kubectl resolves
   them: gumshoe.touches/same-type?, or the same type with one spelled as
   its singular (namespace and namespaces, ingress and ingresses, policy
   and policies), which kubectl accepts for a resource whose singular is
   its kind. Short names (deploy, svc, pvc) need discovery and are not
   resolved."
  [a b]
  (or (touches/same-type? (str a) (str b))
      (let [[r1 g1 s1] (type-parts a)
            [r2 g2 s2] (type-parts b)]
        (and (= s1 s2)
             (or (= g1 g2) (nil? g1) (nil? g2))
             (or (contains? (plural-forms r1) r2) (contains? (plural-forms r2) r1))))))

(defn covers?
  "Pure: whether checklist, a prerequisites map, covers the derived row
   {:key :type}: a key of covering-keys for it names the same type, as
   same-resource? compares types (a plural and its plural.group are one
   type, and so are a singular and its plural; a subresource is its own)."
  [checklist {:keys [key type]}]
  (boolean (some (fn [k] (some #(same-resource? % type) (get checklist k)))
                 (get covering-keys key [key]))))

(defn missing
  "Pure: the rows of derived, a prerequisites map, that checklist does not
   cover, as {:key :type} in checklist order."
  [checklist derived]
  (vec (remove #(covers? checklist %) (prerequisite-rows derived))))

(defn join
  "Pure: declared with the rows of each derived map it does not cover
   joined in, in order: a declaration that already covers every derived
   row is returned unchanged."
  [declared & derived]
  (reduce (fn [acc d]
            (reduce (fn [acc {:keys [key type] :as row}]
                      (if (covers? acc row) acc (update acc key #(conj (vec %) type))))
                    acc (prerequisite-rows d)))
          (or declared {})
          derived))

(defn exceptions
  "Pure: declared without the kubectl-can-* rows derived covers: the
   declaration a spec still needs once derived is joined in. A row under
   an -if-served key is always kept, since a derivation cannot tell a
   type only some clusters serve; every other prerequisite (tools,
   capabilities, secrets, registered checks) is kept as it is, and a key
   left with no rows is dropped."
  [declared derived]
  (reduce (fn [acc key]
            (if-let [kept (seq (remove #(covers? derived {:key key :type (str %)}) (get acc key)))]
              (assoc acc key (vec kept))
              (dissoc acc key)))
          (or declared {})
          (filter #(contains? declared %) derived-keys)))
