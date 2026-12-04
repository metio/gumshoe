;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns gumshoe.testing.prerequisites
  "Test helpers holding a book's kubectl prerequisites to what its code
   does: the reads a run performs and the effect plan it applies.

   checklist runs a change spec once for each scenario, against whatever
   the test stubbed at the shell boundary, and returns the checklist its
   code implies joined with what the spec declares (see
   gumshoe.permissions):

     (prereqs/checklist spec {:target \"shop/web\" :opts {..}})
     (prereqs/checklist spec [{:target \"shop/web\"} {:target \"shop/api\" :opts {..}}])

   The reads are every command the run's read phases start: the select's
   :candidates for the scenario's context, the subject reads, :reads,
   :values and :derive (gumshoe.mutation/derived-context), a :done
   function and each post-check :verify returns, attempted once. The plan
   is what :effect returns over the derived context
   (gumshoe.mutation/planned). A type the declaration already covers is
   not added again, so for a spec whose declaration names everything,
   checklist returns that declaration row for row, and undeclared-reads
   over the checklist and the recorded commands is empty by construction.

   derived returns the parts as data: the declaration, what the plan and
   the reads add, the effects whose permissions cannot be told
   (:underived), the derived rows the declaration leaves out (:missing)
   and the declaration with every derived row taken out (:exceptions),
   which is what the hand declaration needs to name once the rest is
   derived: a type read behind a Helm manifest, the types of an effect
   that applies a manifest, a type only some clusters serve, a tool, a
   capability.

   undeclared-reads compares recorded argvs with a declaration directly,
   for a test that drives a run by other means:

     (is (empty? (prereqs/undeclared-reads (:prerequisites spec) commands)))

   A read is a `kubectl get TYPE ..` (TYPE, TYPE/NAME, or several types
   joined by commas); `get --raw` (discovery), `auth can-i` and every
   other verb are not reads of a type. A type counts as declared when
   :kubectl-can-get or :kubectl-can-get-if-served names it, as
   gumshoe.permissions/same-resource? compares types: a plural and its
   plural.group are one type, as kubectl and RBAC resolve them, and so are
   a singular and its plural (namespace, namespaces). kubectl also accepts
   short names (deploy, pvc) that this does not resolve, so a book spells
   a type in its prerequisites as its reads spell it. A type a run reads that no static declaration can name,
   such as the kind of an object a Helm manifest claims, goes in :except."
  (:require [gumshoe.change :as change]
            [gumshoe.effect :as effect]
            [gumshoe.mutation :as mutation]
            [gumshoe.permissions :as permissions]
            [gumshoe.prerequisites :as prereqs]
            [gumshoe.shell :as shell]
            [gumshoe.touches :as touches]
            [gumshoe.verify :as verify]))

(defn kubectl-reads
  "Pure: the set of resource types the kubectl calls among argvs read with
   get (see gumshoe.permissions/read-types). An argv may start with
   \"kubectl\" or with its first argument."
  [argvs]
  (set (permissions/read-types argvs)))

(defn declared-reads
  "Pure: the set of resource types the prerequisites declare a get
   permission for, unconditionally or where the cluster serves them."
  [prerequisites]
  (set (concat (:kubectl-can-get prerequisites) (:kubectl-can-get-if-served prerequisites))))

(defn undeclared-reads
  "Pure: the sorted resource types argvs read that prerequisites declare no
   get permission for, leaving out the types in except; types compare as
   gumshoe.touches/same-type? compares them."
  ([prerequisites argvs] (undeclared-reads prerequisites argvs nil))
  ([prerequisites argvs except]
   (let [excepted? (fn [t] (some #(permissions/same-resource? % t) except))]
     (vec (sort (for [t (kubectl-reads argvs)
                      :when (not (permissions/covers? prerequisites {:key :kubectl-can-get :type t}))
                      :when (not (excepted? t))]
                  t))))))

;; --- deriving a spec's checklist from a run ----------------------------------------

(def ^:private recorded-vars
  "The captured-command vars every read of gumshoe goes through: stdout-of
   and exit-code-of call execute."
  {#'shell/execute (fn [args] args)
   #'shell/execute-with-stdin (fn [args] (rest args))
   #'shell/execute-env (fn [args] (rest args))})

(defn- recording
  "Calls thunk with every captured command recorded, as it was bound;
   returns [the thunk's value, the argvs in the order they started]."
  [thunk]
  (let [argvs (atom [])
        value (with-redefs-fn
                (into {} (for [[v argv-of] recorded-vars
                               :let [f @v]]
                           [v (fn [& args] (swap! argvs conj (vec (argv-of args))) (apply f args))]))
                thunk)]
    [value @argvs]))

(defn- attempted
  "Calls f, returning nil when it throws: a read phase that fails still
   recorded the commands it started."
  [f]
  (try (f) (catch Exception _ nil)))

(defn- run-reads
  "The read phases of spec for the scenario, as a run makes them: {:ctx}
   or {:problem}."
  [spec {:keys [target opts context cluster]}]
  (let [connection {:context context :cluster cluster}]
    (when-let [candidates (get-in spec [:select :candidates])]
      (when (fn? candidates) (attempted #(doall (candidates context)))))
    (let [{:keys [ctx refusal unread]} (mutation/derived-context spec connection target (or opts {}))]
      (cond
        refusal {:problem (str "the :derive phase was refused: " refusal)}
        unread {:problem (str "a read of the :derive phase did not answer: " unread)}
        :else (do
                (when (fn? (:done spec)) (attempted #((:done spec) ctx)))
                (when (fn? (:verify spec))
                  (doseq [{:keys [check]} (attempted #(doall ((:verify spec) ctx)))
                          :when (fn? check)]
                    (verify/attempt check)))
                {:ctx ctx})))))

(defn- evidence
  "What one run of spec, already normalized, for the scenario implies:
   {:from-reads :from-plan :underived :commands :plan}, or {:problem
   :commands}."
  [spec {:keys [target context cluster] :or {context "ctx" cluster "cluster"} :as scenario}]
  (let [scenario (assoc scenario :context context :cluster cluster)
        [{:keys [ctx problem]} commands] (recording #(run-reads spec scenario))]
    (if problem
      {:problem problem :commands commands}
      (let [{why :refusal value :effect} (mutation/planned spec ctx target)
            plan (when-not why (effect/as-plan value))]
        (cond
          why {:problem why :commands commands}
          (and (some? value) (nil? plan))
          {:problem (str ":effect returned something that is not a plan: " (pr-str value)) :commands commands}
          :else
          (let [{from-plan :prerequisites underived :underived} (permissions/plan-prerequisites plan)]
            {:from-reads (permissions/read-prerequisites commands)
             :from-plan from-plan
             :underived underived
             :commands commands
             :plan (vec plan)}))))))

(defn derived
  "Runs spec's read phases once for each scenario, recording every command
   they start, computes its :effect over each derived context, and returns
   what its code implies:

     {:declared    the checklist the spec declares (its :prerequisites and
                   what its :touches needs, gumshoe.touches/checklist)
      :from-reads  {:kubectl-can-get [..]} the reads imply
      :from-plan   the kubectl-can-* map the plans imply
      :underived   [effects whose permissions cannot be told]
      :checklist   :declared with every derived row it does not cover
      :missing     [{:key :type} derived rows :declared leaves out]
      :exceptions  :declared without the rows the derivation covers
      :commands    [argvs the runs started]
      :plan        [effects of every plan, in scenario order]}

   or {:problem <why> :commands [..]} when, in one scenario, the pick was
   refused, a read of the :derive phase did not answer, or :effect reached
   outside the process or returned something that is not a plan; given
   several scenarios, the problem names the scenario's index.

   scenarios: one scenario map or a vector of them, each taking :target
   the pick, :opts the parsed flags, :context and :cluster the connection
   (\"ctx\" and \"cluster\" when absent). A run derives only what its own
   path through the spec does, so a spec that reads or acts on other types
   in another case (a cluster serving a CRD, an object present or absent)
   needs a scenario for each, or keeps those rows in its declaration."
  [spec scenarios]
  (let [spec (change/normalize spec)
        several? (sequential? scenarios)
        runs (mapv #(evidence spec %) (if several? scenarios [scenarios]))
        commands (into [] (mapcat :commands) runs)]
    (if-let [[i problem] (first (keep-indexed (fn [i r] (when-let [p (:problem r)] [i p])) runs))]
      {:problem (if several? (format "scenario %d: %s" i problem) problem) :commands commands}
      (let [declared (or (touches/checklist spec) {})
            from-reads (apply prereqs/union (map :from-reads runs))
            from-plan (apply prereqs/union (map :from-plan runs))
            implied (prereqs/union from-reads from-plan)]
        {:declared declared
         :from-reads from-reads
         :from-plan from-plan
         :underived (vec (distinct (mapcat :underived runs)))
         :checklist (permissions/join declared from-reads from-plan)
         :missing (permissions/missing declared implied)
         :exceptions (permissions/exceptions declared implied)
         :commands commands
         :plan (into [] (mapcat :plan) runs)}))))

(defn checklist
  "The checklist spec's code implies over scenarios (one scenario map or a
   vector of them), joined with what it declares: the :checklist of
   derived. Throws an ex-info naming the problem when a run could not be
   derived."
  [spec scenarios]
  (let [{:keys [problem] :as result} (derived spec scenarios)]
    (when problem
      (throw (ex-info (str "cannot derive the checklist: " problem) (select-keys result [:problem :commands]))))
    (:checklist result)))
