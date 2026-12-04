;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns gumshoe.testing.refusal
  "A test helper that proves a change's refusal fires for the right reason:
   it refuses while one read does not answer, and lets the change proceed
   once that read answers.

   A test that only asserts that a refusal fired cannot tell a working
   refusal from one that fires whatever the cluster answers, which blocks
   every target, nor from one that fired for an unrelated reason. Both
   polarities have to be watched, against the same stubbed cluster, through
   the spec's real wiring - its subjects, :reads, :values, :derive,
   :recheck, :precondition and :refusal as gumshoe.mutation runs them -
   because the polarity bug usually sits in the wiring and not in the
   predicate.

     (refusal/is-polar
       spec
       {:target  \"apps/web\"
        :read    (refusal/kubectl-get {:type \"secrets\" :namespace \"apps\" :name \"web-tls\"})
        :answer  {:kind \"Secret\" :metadata {:name \"web-tls\" :namespace \"apps\"}}
        :cluster [[(refusal/kubectl-get {:type \"deployments\" :namespace \"apps\" :name \"web\"})
                   deployment]]
        :refusal \"secret apps/web-tls could not be read\"})

   `polarity` runs the spec twice. In the unanswered run, every call
   matching :read gets `unanswered`, a failure no reader takes for an
   answer; in the answered run it gets :answer. Every other call is
   answered from :cluster, the same in both runs. Each run judges the
   change twice, as the engine does:
     :before  before the confirmation, through gumshoe.mutation/prejudge:
              parse-pick, the :derive phase (subjects, :reads, :values,
              :derive), :done, and the prejudgement (:recheck, :refusal
              with :precondition folded in, the pinned and the subject
              objects);
     :after   after the confirmation, through gumshoe.mutation/run-on! with
              the change marked :confirmed? and gumshoe.flow/change!
              replaced by a stand-in that calls the :precondition thunk the
              engine built - the subjects and :reads read again, :recheck,
              :refusal, :precondition and every pin's drift check - and
              never asks, announces, applies or checks anything.
   The polarity holds when both judgements of the unanswered run refuse
   with the reason :refusal names, and both judgements of the answered run
   proceed.

   No real process can start inside the helper. Every command gumshoe.shell
   would run is answered by the stub, a command neither :read nor :cluster
   matches is recorded and fails the polarity, naming the command, and the
   other process launchers are replaced for the duration as well
   (gumshoe.testing.engine/stubbed), so a read that bypasses gumshoe.shell
   is caught too. The command is recorded before anything else happens, so
   a caller that catches the exception still fails the polarity. The kube
   context is pinned to :context (gumshoe.kube-context/*pinned*), so no
   kubeconfig is read either.

   :refusal names the reason the unanswered run must refuse with: a string
   is compared for equality, a regex must match (re-find), a function of
   the reason must return truthy. A reason is what the engine prints after
   \"refusing: \", or, for a read in the :derive phase that did not answer,
   \"could not read what the change rests on - <why>\". A :precondition
   that returned false refuses with `unmet` in both judgements. A vector of
   strings names every message a refusal printing several - a :problems
   gate - must print, in order and nothing else; a refusal that printed
   one message is compared as that string, so [\"x\"] and \"x\" expect the
   same. There is no way to accept any refusal: a broad expectation is how
   an unrelated refusal passes the test.

   :refusing-answer, when given, is what the read under test answers in
   the refusing run instead of `unanswered`: a :problems or :refusal that
   judges what a read returned is proven by one answer it refuses (a
   rollout not finished) and one it lets through (the rollout done), over
   the same read.

   The answered run also checks that :read was made, so a control whose
   read never happens cannot pass, and that :read matched exactly one
   distinct command, so a matcher that also answers another read cannot
   make the gate proceed for the wrong reason.

   A result names every failure as a sentence that says which polarity and
   which judgement did not hold; `is-polar` reports them through
   clojure.test.

   `fail-closed` needs no read named by hand. It proves the other half of
   a gate that fails closed: a change that refuses against a cluster
   answering that nothing exists must still refuse when any one of its
   reads stops answering.

     (refusal/is-fail-closed spec {:target \"apps/web\"})

   It runs both judgements once against that cluster - a command :cluster
   answers as it says, every other `kubectl get` as empty
   (gumshoe.testing.engine/empty-cluster) - and both must refuse, for any
   reason. The reads
   are the distinct commands those runs made, so the list follows the code
   and cannot drift from it. Then, for each read, it runs both judgements
   again with that command answered `unanswered` at every call; and for a
   command a judgement made more than once, such as a subject read again
   after the confirmation, that judgement once more per call, with only
   that call unanswered.
   Every one of those judgements must refuse too: proceeding, skipping the
   change as already done, or throwing is a failure that names the read
   and the judgement. A read that only a silenced run makes is answered
   from the same cluster and is not swept in turn.

   Both helpers judge through gumshoe.mutation/prejudge and run-on!, as
   gumshoe.testing.engine does, because the order of :reads, :recheck,
   :refusal and :precondition is where a hand-rolled harness goes wrong: a
   :refusal comparing its reading with the :recheck's refuses whatever the
   cluster answers in a harness that skips :recheck. They rebind vars with
   with-redefs, so tests using them must not run concurrently with other
   tests that stub the same vars."
  (:require [clojure.string :as str]
            [clojure.test :as test]
            [gumshoe.testing.engine :as engine]))

;; ---------------------------------------------------------------------------
;; answers

(def unanswered
  "What a read that does not answer gets: kubectl could not reach the API
   server (gumshoe.testing.engine/unanswered)."
  engine/unanswered)

(def absent
  "The answer of a named `kubectl get --ignore-not-found` for an object that
   does not exist (gumshoe.testing.engine/absent)."
  engine/absent)

(defn not-found
  "The answer of a named `kubectl get` without --ignore-not-found for an
   object of type that does not exist (gumshoe.testing.engine/not-found)."
  [type name]
  (engine/not-found type name))

(def unmet
  "The reason a :precondition that returned false refuses with, in both
   judgements."
  engine/unmet)

(defn answer
  "The process result a stubbed call returns for answer: a map holding
   :exit is taken as it is ({:exit :out :err}); a string is the output of a
   clean exit; anything else is encoded as JSON, the output of a clean exit
   (an object, a List)."
  [answer]
  (engine/answer answer))

;; ---------------------------------------------------------------------------
;; matchers

(def ^:private value-flags
  "kubectl flags that take their value as the next argument."
  #{"-n" "--namespace" "-l" "--selector" "-o" "--output" "--field-selector"
    "-f" "--filename" "--context" "--request-timeout"})

(defn- positionals
  "The arguments after `get` in a kubectl argv that are neither flags nor
   the values of flags."
  [args]
  (loop [[a & more] args out []]
    (cond
      (nil? a) out
      (value-flags a) (recur (rest more) out)
      (str/starts-with? a "-") (recur more out)
      :else (recur more (conj out a)))))

(defn- namespace-of
  "The namespace an argv names (--namespace=x, --namespace x or -n x),
   :all for --all-namespaces or -A, nil when it names none."
  [argv]
  (loop [[a & more] argv]
    (cond
      (nil? a) nil
      (#{"--all-namespaces" "-A"} a) :all
      (str/starts-with? a "--namespace=") (subs a (count "--namespace="))
      (#{"-n" "--namespace"} a) (first more)
      :else (recur more))))

(defn describe
  "How a failure names a matcher: its :description metadata, or \"the read
   under test\"."
  [matcher]
  (or (:description (meta matcher)) "the read under test"))

(defn kubectl-get
  "A matcher for one `kubectl get`: a function of an argv that is true when
   the argv runs kubectl get with exactly the positional arguments type and
   name (type alone when name is nil, so a listing and a named read never
   match each other), in namespace - a name, :all for --all-namespaces, or
   nil for none, so a cluster-scoped read does not match a namespaced one.
   :args are further arguments that must all appear (\"--selector=app=web\").
   The kube context and the output flags are not compared."
  [{:keys [type name namespace args]}]
  (let [wanted (cond-> [type] name (conj name))
        description (str "kubectl get " (str/join " " wanted)
                         (cond (= :all namespace) " --all-namespaces"
                               namespace (str " --namespace=" namespace)
                               :else "")
                         (when (seq args) (str " " (str/join " " args))))]
    (with-meta
      (fn [argv]
        (let [argv (vec argv)
              get-at (.indexOf ^java.util.List argv "get")]
          (boolean
           (and (= "kubectl" (first argv))
                (<= 0 get-at)
                (= wanted (positionals (subvec argv (inc get-at))))
                (= namespace (namespace-of argv))
                (every? (set argv) args)))))
      {:description description})))

(defn argv-starting
  "A matcher for a command whose argv starts with prefix, such as
   [\"ssh\" \"node-1\"] - for reads that are not kubectl gets."
  [prefix]
  (with-meta
    (fn [argv] (= (seq prefix) (seq (take (count prefix) argv))))
    {:description (str/join " " prefix)}))

;; ---------------------------------------------------------------------------
;; the runs

(defn- run
  "Both judgements of spec with read answered by read-answer and every
   other call from cluster, and the calls they made."
  [spec {:keys [read cluster phases] :as opts} read-answer]
  (let [calls (atom {:all [] :read [] :unstubbed []})
        respond (fn [argv]
                  (if (read argv)
                    (do (swap! calls update :read conj argv) read-answer)
                    (engine/answer-from cluster argv)))
        verdicts (into {}
                       (map (fn [phase] [phase (engine/judge spec opts phase respond calls)]))
                       phases)]
    (assoc verdicts :calls @calls)))

;; ---------------------------------------------------------------------------
;; the verdict

(defn- describe-expected
  "A phrase naming what expected demands of a refusal reason: a string, a
   vector of messages, a pattern, or a predicate."
  [expected]
  (cond
    (string? expected) (pr-str expected)
    (vector? expected) (str "exactly the messages " (pr-str expected))
    (instance? java.util.regex.Pattern expected) (str "a reason matching #\"" expected "\"")
    :else "a reason the given predicate accepts"))

(defn- expected?
  "Whether reason satisfies expected: a vector is compared with the reason's
   shape, a string by equality, a pattern by search, a function by calling
   it. A reason that is not a string satisfies only a function."
  [expected reason]
  (boolean
   (cond
     (vector? expected) (= (engine/reason-shape expected) reason)
     (not (string? reason)) (when (fn? expected) (expected reason))
     (string? expected) (= expected reason)
     (instance? java.util.regex.Pattern expected) (re-find expected reason)
     :else (expected reason))))

(defn- unanswered-failure
  "The failure message for a gate whose read went unanswered, or nil when it
   behaved as required. A refusal must give the expected reason; proceeding
   or throwing is a failure."
  [read-name refusing? expected phase {:keys [verdict reason]}]
  (let [must (format "while %s %s, the gate must refuse with %s" read-name
                     (if refusing? "gives the refusing answer" "does not answer")
                     (describe-expected expected))
        when-said (engine/phase-words phase)]
    (case verdict
      :refused (when-not (expected? expected reason)
                 (format "%s, but %s it refused with another reason: %s" must when-said (pr-str reason)))
      :proceeds (format "%s, but %s it proceeded" must when-said)
      :done (format "%s, but %s it skipped the change as already done" must when-said)
      :threw (format "%s, but %s it threw: %s" must when-said reason))))

(defn- answered-failure
  "The failure message for a gate whose read was answered, or nil when it
   proceeded. A refusal, a skip as already done, and a throw are failures."
  [read-name phase {:keys [verdict reason]}]
  (let [must (format "once %s answers, the gate must proceed" read-name)
        when-said (engine/phase-words phase)]
    (case verdict
      :proceeds nil
      :refused (format "%s, but %s it refused: %s" must when-said (pr-str reason))
      :done (format "%s, but %s it skipped the change as already done" must when-said)
      :threw (format "%s, but %s it threw: %s" must when-said reason))))

(defn- call-failures
  "The failure messages about the calls of both runs: every unstubbed command
   that was attempted, and the reads the answered run made."
  [read-name {:keys [unanswered answered]}]
  (let [unstubbed (concat (get-in unanswered [:calls :unstubbed])
                         (get-in answered [:calls :unstubbed]))
        reads (distinct (get-in answered [:calls :read]))]
    (concat
     (engine/unstubbed-failures unstubbed)
     (cond
       (empty? reads)
       [(format "%s was never made in the answered run, so this control proves nothing about it" read-name)]
       (< 1 (count reads))
       [(format "%s matched %d distinct commands, so more than one read was answered: %s - narrow the matcher to one read"
                read-name (count reads) (str/join "; " (map #(str/join " " %) reads)))]))))

(defn polarity
  "Runs spec against a stubbed cluster twice, once with the read under test
   unanswered and once answered, and judges both polarities (see the
   namespace doc). opts:
     :read     a matcher (fn [argv] -> bool) naming the read under test,
               such as kubectl-get returns; required
     :answer   what the read under test answers in the answered run (see
               answer); required
     :refusal  the reason the unanswered run must refuse with: a string,
               a regex, a predicate, or a vector of every message it must
               print; required
     :refusing-answer
               what the read under test answers in the refusing run, in
               place of `unanswered` (see answer)
     :cluster  the answers to every other call, the same in both runs: a
               seq of [matcher answer] pairs, the first match winning, or
               a function of argv returning an answer or nil
     :target   the pick, as the change's select would hand it
     :opts     the parsed flags
     :context  the kube context the run is pinned to (default
               \"polarity-control\")
     :phases   which judgements to make (default [:before :after])
   Returns {:holds? bool :failures [sentence ..] :unanswered {..}
   :answered {..}}, where each run holds the verdict of each judgement,
   {:verdict :refused|:proceeds|:done|:threw :reason ..}, and the :calls
   it made."
  [spec {:keys [read refusal phases context] :as opts}]
  (when-not (fn? read)
    (throw (IllegalArgumentException. "polarity needs :read, a matcher naming the read under test")))
  (when-not (contains? opts :answer)
    (throw (IllegalArgumentException. "polarity needs :answer, what the read under test answers in the answered run")))
  (when-not (or (string? refusal) (instance? java.util.regex.Pattern refusal) (fn? refusal)
                (and (vector? refusal) (seq refusal) (every? #(and (string? %) (not (str/blank? %))) refusal)))
    (throw (IllegalArgumentException. "polarity needs :refusal, the reason the gate must refuse with - a string, a regex, a predicate or a non-empty vector of messages")))
  (let [opts (assoc opts
                    :phases (or phases engine/phases)
                    :context (or context "polarity-control"))
        read-name (describe read)
        refusing? (contains? opts :refusing-answer)
        runs {:unanswered (run spec opts (if refusing? (answer (:refusing-answer opts)) unanswered))
              :answered (run spec opts (answer (:answer opts)))}
        failures (vec (concat
                       (call-failures read-name runs)
                       (keep #(unanswered-failure read-name refusing? refusal % (get-in runs [:unanswered %])) (:phases opts))
                       (keep #(answered-failure read-name % (get-in runs [:answered %])) (:phases opts))))]
    (assoc runs :holds? (empty? failures) :failures failures)))

(defn is-polar
  "polarity as a clojure.test assertion: passes when both polarities hold,
   else fails with every failure, one per line. Returns the result of
   polarity."
  [spec opts]
  (let [{:keys [holds? failures] :as result} (polarity spec opts)]
    (test/do-report {:type (if holds? :pass :fail)
                     :message (if holds?
                                (str "refusal polarity holds for " (describe (:read opts)))
                                (str "refusal polarity does not hold:\n  " (str/join "\n  " failures)))
                     :expected (list 'polar? (describe (:read opts)))
                     :actual (if holds? :holds failures)})
    result))

;; ---------------------------------------------------------------------------
;; failing closed on every read

(defn- silencer
  "A function of no arguments returning a fresh predicate of an argv that
   is true for the calls of silence: every call of its :command, or with
   :nth only the nth call of it. Each judgement takes a fresh predicate,
   so a judgement counts its own calls."
  [{:keys [command nth]}]
  (fn []
    (let [seen (atom 0)]
      (fn [argv]
        (and (= command argv)
             (let [i (swap! seen inc)]
               (or (nil? nth) (= nth i))))))))

(def ^:private silent-nowhere
  (constantly (constantly false)))

(defn- judge-silenced
  "The judgements of scenario - only the :phase of silence when it names
   one - with the calls silence picks answered `unanswered` and every
   other call by world: {phase {:verdict .. :reason .. :calls {:all [..]
   :silenced [..] :unstubbed [..]}}}."
  [spec scenario world silence-spec]
  (let [silence (if (map? silence-spec) (silencer silence-spec) silence-spec)
        phases (if-let [phase (when (map? silence-spec) (:phase silence-spec))]
                 [phase]
                 (:phases scenario))]
    (into {}
          (map (fn [phase]
                 (let [calls (atom {:all [] :silenced [] :unstubbed []})
                       silent? (silence)
                       respond (fn [argv]
                                 (if (silent? argv)
                                   (do (swap! calls update :silenced conj argv) unanswered)
                                   (world argv)))
                       verdict (engine/judge spec scenario phase respond calls)]
                   [phase (assoc verdict :calls @calls)])))
          phases)))

(defn- answered-calls
  "The calls a judgement made that something answered."
  [{{:keys [all unstubbed]} :calls}]
  (remove (set unstubbed) all))

(defn silences
  "Pure: what fail-closed silences, one at a time, given the baseline
   judgements {phase {:calls {:all [..] :unstubbed [..]}}}: every distinct
   command the judgements made and something answered, as {:command
   argv}, in the order first made; and, for a command one judgement made
   more than once, each of those calls alone in that judgement, as
   {:command argv :phase phase :nth n}, n counting from 1."
  [baseline]
  (let [answered (map (fn [[phase verdict]] [phase (answered-calls verdict)]) baseline)
        commands (distinct (mapcat second answered))]
    (vec (mapcat (fn [command]
                   (cons {:command command}
                         (for [[phase calls] answered
                               :let [n (count (filter #{command} calls))]
                               :when (< 1 n)
                               i (range 1 (inc n))]
                           {:command command :phase phase :nth i})))
                 commands))))

(defn- ordinal
  [n]
  (str n (if (#{11 12 13} (mod n 100))
           "th"
           (case (mod n 10) 1 "st" 2 "nd" 3 "rd" "th"))))

(defn describe-silence
  "How a failure names silence: the command, or the one call of it in one
   judgement."
  [{:keys [command nth]}]
  (if nth
    (format "the %s call of %s (its other calls answering)" (ordinal nth) (str/join " " command))
    (str/join " " command)))

(defn- world-words
  [cluster]
  (if cluster
    "the scenario's cluster, which answers that nothing else exists"
    "a cluster answering that nothing exists"))

(defn- not-refused
  "The end of a failure sentence for a verdict that is not a refusal, or
   nil for a refusal."
  [phase {:keys [verdict reason]}]
  (let [when-said (engine/phase-words phase)]
    (case verdict
      :refused nil
      :proceeds (format "but %s it proceeded" when-said)
      :done (format "but %s it skipped the change as already done" when-said)
      :threw (format "but %s it threw: %s" when-said reason))))

(defn- baseline-failures
  [world-said phases baseline]
  (for [phase phases
        :let [tail (not-refused phase (get baseline phase))]
        :when tail]
    (format "against %s, the change must refuse, %s - fail-closed sweeps only a change that refuses there"
            world-said tail)))

(defn- sweep-failures
  [world-said phases sweeps]
  (for [{:keys [silence] :as sweep} sweeps
        phase phases
        :when (contains? sweep phase)
        :let [tail (not-refused phase (get sweep phase))]
        :when tail]
    (format "while %s does not answer, the change must still refuse, as it does against %s, %s"
            (describe-silence silence) world-said tail)))

(defn fail-closed
  "Proves that spec, which refuses against a cluster answering that
   nothing exists, still refuses when any one of its reads stops answering
   (see the namespace doc). No read is named by hand: the reads are the
   commands the baseline judgements made. scenario:
     :target   the pick, as the change's select would hand it
     :opts     the parsed flags
     :cluster  answers that take precedence over the empty cluster, in
               every run: a seq of [matcher answer] pairs, the first match
               winning, or a function of argv returning an answer or nil;
               a command neither it nor the empty cluster answers, such as
               `auth can-i`, ssh or `get --raw`, fails the sweep naming it
     :context  the kube context the run is pinned to (default
               \"fail-closed-control\")
     :phases   which judgements to make (default [:before :after])
   Returns {:holds? bool :failures [sentence ..] :baseline {phase
   verdict} :silences [silence ..] :sweeps [{:silence .. phase verdict
   ..} ..]}, where a verdict is {:verdict :refused|:proceeds|:done|:threw
   :reason .. :calls ..}. The sweep runs only when every baseline
   judgement refused; otherwise the baseline failures are the result."
  [spec {:keys [cluster phases context] :as scenario}]
  (let [scenario (assoc scenario
                        :phases (or phases engine/phases)
                        :context (or context "fail-closed-control"))
        phases (:phases scenario)
        world (engine/over-empty cluster)
        world-said (world-words cluster)
        baseline (judge-silenced spec scenario world silent-nowhere)
        refused? (empty? (baseline-failures world-said phases baseline))
        silences (if refused? (silences baseline) [])
        sweeps (vec (for [silence silences]
                      (assoc (judge-silenced spec scenario world silence) :silence silence)))
        unstubbed (mapcat #(get-in % [:calls :unstubbed])
                          (concat (vals baseline) (mapcat #(vals (dissoc % :silence)) sweeps)))
        failures (vec (concat
                       (engine/unstubbed-failures unstubbed)
                       (baseline-failures world-said phases baseline)
                       (when (and refused? (empty? silences))
                         ["the change made no read the stubbed cluster answered, so no read could stop answering and the sweep proves nothing"])
                       (sweep-failures world-said phases sweeps)))]
    {:holds? (empty? failures)
     :failures failures
     :baseline baseline
     :silences silences
     :sweeps sweeps}))

(defn is-fail-closed
  "fail-closed as a clojure.test assertion: passes when the change refuses
   against the empty cluster and keeps refusing while any one of its reads
   does not answer, else fails with every failure, one per line. Returns
   the result of fail-closed."
  [spec scenario]
  (let [{:keys [holds? failures silences] :as result} (fail-closed spec scenario)]
    (test/do-report {:type (if holds? :pass :fail)
                     :message (if holds?
                                (format "the change fails closed on each of its %d silenced reads" (count silences))
                                (str "the change does not fail closed:\n  " (str/join "\n  " failures)))
                     :expected (list 'fail-closed? (:target scenario))
                     :actual (if holds? :holds failures)})
    result))
