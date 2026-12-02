;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns gumshoe.verify
  "Post-checks: after a change, prove that the intended state actually holds.
   Kubernetes is eventually consistent, so checks are retried until they pass
   or a timeout elapses.

   Two refinements make the wait useful and honest:
   - :soft? checks treat a timeout as a best-effort caveat, not a failure -
     for state that only converges on a pod restart or a background compaction,
     where the operation itself succeeded and only the auto-confirmation could
     not complete in time.
   - :watch turns the dead polling time into live diagnosis: a sampler run
     each interval, whose new signals (a Warning event, a resizer error) are
     surfaced the moment they appear, so the operator learns something is wrong
     while waiting instead of after.

   A check runs under kubectl/*strict-reads*: a read that did not answer
   counts as not-yet-verified, so a check asserting an absence or a negation
   waits for an answer instead of holding on the nil a failed read returns.
   A read that answered NotFound still returns nil, so a deletion check holds.
   The :watch and :abort samplers read lax.

   A post-check fails closed. One that did not get an answer never holds,
   and one about the state of an object never holds on an object that does
   not exist: build it on object-holds?, which is false for nil. Only a
   check whose success is an absence - something deleted, nothing left -
   holds on NotFound, and it says so with :verifies-absence? true.
   fail-closed-findings tests a set of checks against both rules.

   A check about every member of a set declares the set instead of folding
   it into its :check: :over, a collection or a function returning one,
   and :each, a function judging one member. Over members it holds when
   :each holds for every one. Over no member it proves nothing, so it never
   counts as held: a run reports it as unconfirmed, \"nothing to verify\",
   and a change is never judged done on it. A function :over is read again
   on every attempt, so a set that is empty only until the change lands is
   waited for; a collection :over cannot change, so an empty one is judged
   at once."
  (:require [clojure.string :as str]
            [gumshoe.kubectl :as kubectl]
            [gumshoe.outcome :as outcome]
            [gumshoe.progress :as progress]
            [gumshoe.reads.result :as result]
            [gumshoe.shell :as shell]
            [gumshoe.stdout :as stdout]
            [gumshoe.testing.commands :as commands]))

(def ^:dynamic *clock*
  "The clock a post-check waits by: :now returns the wall clock in
   milliseconds and :sleep waits for a number of milliseconds. A test binds
   one that advances without sleeping, so it can show a check is judged
   within its own window."
  {:now (fn [] (System/currentTimeMillis))
   :sleep (fn [ms] (Thread/sleep (long ms)))})

(def vacuous
  "What check-of's function returns when the set a quantified check
   declares is empty."
  ::vacuous)

(defn quantified?
  "Whether post-check c declares the set it judges, :over with :each."
  [c]
  (contains? c :over))

(defn well-formed?
  "Whether post-check c has a :description string and either a :check
   function or, quantified, an :over that is a collection, nil or a
   function together with an :each it can call on a member (a function,
   a keyword, a set) and no :check."
  [{:keys [description check over each] :as c}]
  (and (map? c)
       (string? description)
       (if (quantified? c)
         (and (not (contains? c :check)) (ifn? each) (or (fn? over) (coll? over) (nil? over)))
         (fn? check))))

(defn check-of
  "The function that judges post-check c once: its :check, or for a
   quantified check one that returns `vacuous` when :over is empty and
   otherwise whether :each holds for every member."
  [{:keys [check over each] :as c}]
  (if (quantified? c)
    (fn []
      (let [members (if (fn? over) (over) over)]
        (if (empty? members)
          vacuous
          (every? #(boolean (each %)) members))))
    check))

(defn object-holds?
  "Whether object exists and (holds? object) is true. A post-check about the
   state of an object judges it through here, so that an object no read
   found - NotFound, or the nil of a lax read that did not answer - never
   verifies a state."
  [object holds?]
  (boolean (and (some? object) (holds? object))))

(defn attempt
  "One run of check as eventually runs it, with strict reads: true when it
   held, :vacuous when it quantified over an empty set, the message of a
   read that did not answer, or false. Only true is a check that held."
  [check]
  (try (binding [kubectl/*strict-reads* true]
         (let [result (check)]
           (if (= vacuous result) :vacuous (boolean result))))
       (catch clojure.lang.ExceptionInfo e
         (if (result/unread-exception? e) (ex-message e) false))
       (catch Exception _ false)))

(defn bounded-attempt
  "One attempt of check, as attempt runs it, given at most limit-ms to return:
   its result, or a message saying it did not return in time. A check that
   blocks without a timeout of its own is abandoned there instead of holding
   the post-check, and the book, forever."
  [check limit-ms]
  (let [work (future (attempt check))
        result (try (deref work limit-ms ::timed-out)
                    (finally
                      ;; also when this thread is interrupted while it waits,
                      ;; which reaches only this thread, not the attempt's
                      (when-not (realized? work) (future-cancel work))))]
    (if (= ::timed-out result)
      (format "the check did not return within %ds" (quot limit-ms 1000))
      result)))

(defn- abort-reason
  "The reason abort names, or nil when it names none or throws. Called once
   per attempt, so the reason judged is the reason printed."
  [abort]
  (when abort
    (try (abort) (catch Exception _ nil))))

(defn- print-detail!
  "The text detail names, printed under a timed-out check; nothing when it
   names none or throws."
  [detail]
  (when-let [text (when detail (try (detail) (catch Exception _ nil)))]
    (stdout/err-println (str "  last seen: " text))))

(defn- verdict!
  "Prints how a check ended. Inside a task list the check's row carries the
   mark, so the line underneath is plain text; elsewhere it carries the
   outcome's mark."
  [outcome text]
  (if (progress/in-step?) (stdout/note text) (stdout/line outcome text)))

(defn- nothing-to-verify!
  "Records and prints a check that quantified over an empty set: it proved
   nothing, so the run may not claim it verified. Returns true, as a :soft?
   check that ran out of time does, with a caveat."
  [description]
  (verdict! :finding (str "nothing to verify: " description " - the set it checks is empty"))
  (outcome/unconfirmed! (str "nothing to verify: " description))
  (progress/caveat!)
  true)

(defn- judge
  "eventually's wait for one post-check, printing as it goes."
  [{:keys [description over timeout interval soft? watch abort detail] :or {timeout 60 interval 5} :as config}]
  (if-not (well-formed? config)
    (do (verdict! :failure "refusing a malformed post-check: it needs a :description string and a :check function, or an :over and an :each function")
        false)
    (let [check (check-of config)
          empty-fails? (= :fails (::empty config))
          {:keys [now sleep]} *clock*
          start (now)
          deadline (+ start (* 1000 timeout))
          interval-ms (* 1000 (max interval 1))]
      (loop [;; Prime the dedup set with a baseline sample, so the pre-existing
             ;; signal backlog (Kubernetes Warning events persist ~1h, a ceph log
             ;; tail) is not reported as if it appeared during this wait. Only
             ;; signals that show up after the change are surfaced.
             seen (if watch (try (set (watch)) (catch Exception _ #{})) #{})]
        (let [result (bounded-attempt check (max interval-ms (- deadline (now))))
              unread (cond
                       (string? result) (str " - the last read did not answer: " result)
                       (= :vacuous result) " - the set it checks is empty, so there is nothing to verify")
              reason (when-not (true? result) (abort-reason abort))
              at (now)]
          (cond
            (true? result)
            ;; inside a task list the row itself says verified
            (do (when-not (progress/in-step?) (stdout/ok (str "verified: " description)))
                true)

            reason
            (do (verdict! :failure (format "NOT verified: %s - %s" description reason))
                false)

            ;; a set that cannot change is judged at once; one read again
            ;; on every attempt may still fill until the window ends
            (and (= :vacuous result) (not empty-fails?) (or (not (fn? over)) (>= at deadline)))
            (nothing-to-verify! description)

            (>= at deadline)
            (if soft?
              (do (verdict! :finding (format "could not confirm within %ds (best effort): %s%s" timeout description (str unread)))
                  (print-detail! detail)
                  (verdict! :finding "the operation itself reported no error - confirm by hand if in doubt")
                  (outcome/unconfirmed! description)
                  (progress/caveat!)
                  true)
              (do (verdict! :failure (format "NOT verified within %ds: %s%s" timeout description (str unread)))
                  (print-detail! detail)
                  false))

            :else
            (do (progress/status! (format "waiting for: %s (%d/%ds)" description (quot (- at start) 1000) timeout))
                (sleep (min interval-ms (max 0 (- deadline at))))
                (let [fresh (when watch
                              (try (seq (remove seen (watch))) (catch Exception _ nil)))]
                  (doseq [signal fresh]
                    (stdout/warn (str "while waiting — " signal)))
                  (recur (into seen fresh))))))))))

(defn- warnings!
  "Prints the warnings a check's reads wrote. Inside a task list they join the
   check's row, which draws them one level in under itself; elsewhere they go
   two levels in under the verdict line."
  [warnings]
  (if (progress/in-step?)
    (run! #(stdout/line :finding %) warnings)
    (stdout/child-warnings warnings)))

(defn eventually
  "Retries check until it returns truthy or timeout (seconds) elapses on the
   wall clock, counting the time each attempt takes. Exceptions inside check
   count as not-yet-verified, among them a strict read that did not answer.
   Each attempt gets the time left before the deadline, and at least one
   interval, so a check that hangs ends the wait at most one interval late. A
   malformed post-check is refused. Returns the verdict - true when verified,
   true-with-a-warning when a :soft? check times out (recorded with
   outcome/unconfirmed!), false when a hard check times out.

   :abort (fn [] -> reason or nil) names a state the check can no longer reach
   from, such as an operation that failed: the wait ends at once with the
   reason, a :soft? check included, instead of running out its timeout.

   :detail (fn [] -> text or nil) says how the state the check judged last
   stood; it is printed when the check times out, so a check that never
   held names what it last saw instead of only what it waited for.

   A quantified check (:over and :each) over an empty set proves nothing:
   it is recorded with outcome/unconfirmed! as \"nothing to verify\" and
   returns true with a caveat, as a timed-out :soft? check does, unless it
   carries ::empty :fails, which waits out its window and fails instead.

   A warning a read of the check wrote - a deprecation notice, say - is shown
   once under the check, however many attempts read it: inside a task list
   as part of the check's row, elsewhere under its verdict line."
  [config]
  (let [{:keys [value warnings]} (shell/collecting-warnings #(judge config))]
    (warnings! warnings)
    value))

(defn unobservable
  "A post-check for an outcome nothing records, so it cannot be verified:
   it is :soft? and never holds, so the run ends successful and its banner
   says NOT confirmed with `description`, and `why` is printed beside it.
   Declare one beside the checks that can be observed, instead of a check
   that passes on the change's own write and so claims what it never saw."
  [description why]
  {:description description
   :soft? true :timeout 0 :interval 1
   :check (constantly false)
   :detail (constantly why)})

(defn- check-step
  "A post-check as a row of a task list: it runs through eventually, and
   settles as \"verified: …\" only when eventually returned true without a
   caveat. A check that throws or returns anything else is a failed row."
  [{:keys [description] :as check}]
  {:label (if (string? description) description "a malformed post-check")
   :run (fn []
          (let [held (eventually check)]
            (cond
              (not (true? held)) {:ok? false :value held}
              (progress/caveated?) {:ok? true :value held}
              :else {:ok? true :value held :label (str "verified: " description)})))})

(defn all
  "Runs every post-check in order, as a task list each row of which fills in
   as its check resolves; all of them must hold. A :soft? check that times out
   still counts as held, draws as a caveat, and is recorded as unconfirmed, so
   the banner names it instead of claiming verification. Every check that did
   not hold is recorded by its description, so the banner names it."
  [checks]
  (let [results (progress/run-steps (mapv check-step checks) {:stop-on-failure? false})
        held? (every? #(true? (:value %)) results)]
    (outcome/unverified! (keep (fn [[check result]]
                                 (when-not (true? (:value result))
                                   (let [d (:description check)] (if (string? d) d "a malformed post-check"))))
                               (map vector checks results)))
    (outcome/verified! held?)
    held?))

;; --- failing closed ------------------------------------------------------------------

(def ^:private unanswered
  {:exit 1 :out "" :err "Unable to connect to the server: dial tcp 192.0.2.1:6443: i/o timeout"})

(defn- answered-absent
  "What a cluster holding nothing answers for argv: NotFound for a kubectl get
   of one named object, an empty list for a listing, and no output for a get
   that ignores a missing object or prints names or a jsonpath. Every other
   command fails as an unreachable host does, since only the API server can
   answer that something does not exist."
  [argv]
  (let [positional (remove #(str/starts-with? % "-") (rest (drop-while #(not= "get" %) argv)))]
    (cond
      (not (and (= "kubectl" (first argv)) (some #{"get"} argv))) unanswered
      (some #(or (= "--ignore-not-found" %)
                 (str/starts-with? % "--output=name")
                 (str/starts-with? % "--output=jsonpath"))
            argv)
      {:exit 0 :out "" :err ""}
      (second positional)
      {:exit 1 :out "" :err (format "Error from server (NotFound): %s \"%s\" not found" (first positional) (second positional))}
      :else {:exit 0 :out "{\"apiVersion\":\"v1\",\"items\":[]}" :err ""})))

(defn fail-closed-findings
  "The checks among post-checks that hold where they must not, as
   {:description .. :answer :unanswered|:absent}. Each check runs once, as
   eventually runs it, with a scripted runner answering every command:
   once as a cluster that does not answer, where no check may hold, and
   once as a cluster that answers that nothing exists, where only a check
   declaring :verifies-absence? may hold. Every read a post-check makes runs
   a command through gumshoe.shell, so nothing is reached; a check
   that talks to a host by other means is outside what this can judge."
  [post-checks]
  (vec (for [{:keys [description verifies-absence?] :as post-check} post-checks
             :let [check (check-of post-check)]
             [answer respond] [[:unanswered (constantly unanswered)] [:absent answered-absent]]
             :when (not (and (= :absent answer) verifies-absence?))
             :when (true? (shell/with-runner (commands/answering (fn [& argv] (respond (vec argv))))
                            (attempt check)))]
         {:description description :answer answer})))
