;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns gumshoe.testing.plan
  "A test helper holding a mutation spec's dry-run plan to the evidence its
   effect runs on.

   A change shows the operator its :items and applies its :effect. check
   runs the spec's :derive phase once - the subject reads, :reads, :values
   and :derive, through gumshoe.mutation/derived-context, against whatever
   the test stubbed at the shell boundary - then computes :items and
   :effect over that one context through gumshoe.mutation/planned, and
   asserts that every object the effect plan touches is named by what the
   items list. It fails when the items leave out part of the plan, and
   when :items or :effect reads anything themselves: planned refuses a
   command or an HTTP request either starts, and check wraps the test's
   stubs of gumshoe.shell and gumshoe.http so that a stubbed read is
   refused the same way a real one is.

     (plan/check spec {:target \"shop/web\" :opts {..}})
     (plan/covers! spec {:target \"shop/web\"})   ; inside a deftest

   Objects are identified as {:type :namespace :name} refs.

   Touched: the objects each effect of the plan touches, by the rules of
   gumshoe.touched/touched. An unidentified effect fails the check,
   because what it touches cannot be compared with the items. The
   scenario's :touches, (fn [effect] -> refs or nil), names what an effect
   touches before those rules are tried: refs, [] for an effect that
   touches no cluster object (an ssh command on a host), nil to fall back
   to them.

   Listed: an item names a ref when the item, printed with str and split
   into words, holds the ref's name as a word, and, for a ref with a
   namespace, holds <namespace>/<name> or the namespace as a word as well,
   both in that one item. A word is split again at /, so \"deployment/web\"
   names web. The type is not compared: items name an object as the
   operator reads it (\"Deployment shop/web\", \"shop/web\", \"node n1\"),
   and kubectl spells one type many ways (deploy, deployment,
   deployments.apps, Deployment). A ref that no item names is :missing, and
   the failure lists each one as <type> <namespace>/<name>.

   Declared: a spec that declares :touches (see gumshoe.touches) is also
   held to its declaration. Each object a `kubectl patch`, `annotate` or
   `label` effect touches must be declared under :patch, and each object a
   `kubectl delete` touches under :delete, by name, a type of the same
   plural and, where the declared ref names one, namespace. An object the
   declaration leaves out is :undeclared, and the failure lists each one
   as <verb> <type> <namespace>/<name>, because a permission checklist
   derived from the declaration would not name its type. A declared object
   the plan leaves alone is no failure: a change may skip an object that is
   absent or already done."
  (:require [clojure.string :as str]
            [clojure.test :as test]
            [gumshoe.change :as change]
            [gumshoe.effect :as effect]
            [gumshoe.http :as http]
            [gumshoe.mutation :as mutation]
            [gumshoe.offline :as offline]
            [gumshoe.shell :as shell]
            [gumshoe.touched :as objects]
            [gumshoe.touches :as touch]))

;; --- what an effect touches ----------------------------------------------------------
;; The rules live in gumshoe.touched, which the engine derives a change's
;; confirmation lines from; these delegate to it.

(defn parse-kubectl-args
  "Pure: kubectl arguments as {:positionals [..] :flags {name value}} (see
   gumshoe.touched/parse-kubectl-args)."
  [args]
  (objects/parse-kubectl-args args))

(defn raw-path-ref
  "Pure: the object a Kubernetes API path names, or nil (see
   gumshoe.touched/raw-path-ref)."
  [path]
  (objects/raw-path-ref path))

(defn manifest-refs
  "Pure: the refs of the objects a manifest holds, or nil (see
   gumshoe.touched/manifest-refs)."
  [stdin namespace]
  (objects/manifest-refs stdin namespace))

(defn touched
  "Pure: {:refs [..]} the refs one effect touches, or {:unidentified
   effect} (see gumshoe.touched/touched). touches, when given, is asked
   first."
  ([effect] (objects/touched effect))
  ([effect touches] (objects/touched effect touches)))

;; --- what the items list -------------------------------------------------------------

(defn- words
  [item]
  (let [ws (->> (str/split (str item) #"[\s,;:()\[\]{}\"'<>=@|]+")
                (map #(str/replace % #"[.!?]+$" ""))
                (remove str/blank?))]
    {:words (set ws)
     :parts (into (set ws) (mapcat #(str/split % #"/")) ws)}))

(defn names?
  "Pure: whether one confirmation item names ref (see the namespace doc)."
  [item {:keys [namespace name]}]
  (let [{w :words p :parts} (words item)
        qualified (str namespace "/" name)]
    (boolean
     (and (seq name)
          (contains? p name)
          (or (str/blank? namespace)
              (contains? p namespace)
              (some #(or (= qualified %) (str/ends-with? % (str "/" qualified))) w))))))

(defn listed?
  "Pure: whether one of items names ref."
  [items ref]
  (boolean (some #(names? % ref) items)))

(defn describe-ref
  "<type> <namespace>/<name>, or <type> <name> without a namespace (see
   gumshoe.touched/describe-ref)."
  [ref]
  (objects/describe-ref ref))

(defn declared-verb
  "Pure: the verb of gumshoe.touches/verbs a :touches declaration lists the
   objects of effect under, or nil (see gumshoe.touched/declared-verb)."
  [effect]
  (objects/declared-verb effect))

(defn undeclared
  "Pure: the objects plan patches or deletes that declaration, a :touches
   declaration, does not list under the verb that acts on them, as
   {:verb :ref}, each once in plan order. touches names what an effect
   touches before the rules of touched are tried."
  [declaration plan touches]
  (into []
        (comp (mapcat (fn [effect]
                        (when-let [verb (declared-verb effect)]
                          (for [ref (:refs (touched effect touches))]
                            {:verb verb :ref ref}))))
              (distinct)
              (remove (fn [{:keys [verb ref]}] (touch/declares? declaration verb ref))))
        (or (effect/as-plan plan) [])))

(defn coverage
  "Pure: how items cover plan. {:touched [refs, each once, in plan order]
   :missing [the touched refs no item names] :unidentified [effects whose
   objects cannot be told]}, and, given a :touches declaration,
   :undeclared [{:verb :ref} the plan patches or deletes outside it]."
  ([items plan touches] (coverage items plan touches nil))
  ([items plan touches declaration]
   (let [results (map #(touched % touches) (or (effect/as-plan plan) []))
         refs (into [] (comp (mapcat :refs) (distinct)) results)]
     (cond-> {:touched refs
              :missing (vec (remove #(listed? items %) refs))
              :unidentified (vec (keep :unidentified results))}
       (some? declaration) (assoc :undeclared (undeclared declaration plan touches))))))

;; --- running a spec ------------------------------------------------------------------

(def ^:private guarded-vars
  "The vars every command and every request of gumshoe goes through, which
   a test stubs; check wraps them so a stub refuses inside
   gumshoe.offline/forbidding as the real one does."
  [#'shell/execute #'shell/execute-with-stdin #'shell/execute-env #'shell/stdout-of
   #'shell/exit-code-of #'shell/run-with-output #'shell/run-with-output-env
   #'shell/run-attributed #'shell/capture-line #'shell/pipe-to!
   #'shell/start-alongside
   #'http/request #'http/fetch #'http/fetch-lines!])

(defn- guarding
  "thunk with each of guarded-vars, as the test bound it, checking
   gumshoe.offline before it runs."
  [thunk]
  (with-redefs-fn
    (into {} (for [v guarded-vars
                   :let [f @v]]
               [v (fn [& args] (offline/check! args) (apply f args))]))
    thunk))

(defn failure
  "Pure: why a check result fails, as lines, or nil when it passes."
  [{:keys [problem missing unidentified undeclared]}]
  (cond
    problem [problem]
    (or (seq missing) (seq unidentified) (seq undeclared))
    (concat
     (when (seq missing)
       (cons "the effect plan touches objects the dry-run plan (:items) does not list:"
             (map #(str "  " (describe-ref %)) missing)))
     (when (seq unidentified)
       (cons "the effect plan holds effects whose objects cannot be told - name them with :touches:"
             (map #(str "  " (effect/describe %)) unidentified)))
     (when (seq undeclared)
       (cons "the effect plan patches or deletes objects the spec's :touches does not declare, so its derived checklist misses them:"
             (map (fn [{:keys [verb ref]}] (str "  " (name verb) " " (describe-ref ref))) undeclared))))
    :else nil))

(defn check
  "Runs spec's :derive phase once for the scenario, computes its :items and
   :effect over that context, and compares them (see the namespace doc).

   scenario: :target the pick, :opts the parsed flags, :context and
   :cluster the connection (\"ctx\" and \"cluster\" when absent), :touches
   (fn [effect] -> refs or nil).

   Returns {:ok? :items :plan :touched :missing :unidentified :failure},
   with :undeclared when the spec declares :touches,
   or {:ok? false :problem <why> :failure [<why>]} when the pick was
   refused, a read of the :derive phase did not answer, or :items or
   :effect reached outside the process."
  [spec {:keys [target opts context cluster touches] :or {context "ctx" cluster "cluster"}}]
  (let [spec (change/normalize spec)
        connection {:context context :cluster cluster}
        {:keys [ctx refusal unread]} (mutation/derived-context spec connection target (or opts {}))
        result (cond
                 refusal {:problem (str "the :derive phase was refused: " refusal)}
                 unread {:problem (str "a read of the :derive phase did not answer: " unread)}
                 :else (let [{:keys [items effect] why :refusal} (guarding #(mutation/planned spec ctx target))]
                         (if why
                           {:problem why}
                           (let [plan (effect/as-plan effect)]
                             (if (and (some? effect) (nil? plan))
                               {:problem (str ":effect returned something that is not a plan: " (pr-str effect))}
                               (merge {:items (vec items) :plan (vec plan)}
                                      (coverage items plan touches (:touches spec))))))))
        why (failure result)]
    (assoc result :ok? (nil? why) :failure (some-> why vec))))

(defn covers!
  "check, reported to clojure.test as one assertion: a failure's message
   lists the objects missing from the dry-run plan, the effects it cannot
   identify, or the problem. Returns the check result."
  [spec scenario]
  (let [{:keys [ok? failure items] :as result} (check spec scenario)]
    (test/do-report {:type (if ok? :pass :fail)
                     :message (if ok?
                                "the dry-run plan lists every object the effect touches"
                                (str/join "\n" failure))
                     :expected '(every touched object listed in :items)
                     :actual (if ok? items (select-keys result [:items :missing :unidentified :undeclared :problem]))})
    result))
