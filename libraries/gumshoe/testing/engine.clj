;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns gumshoe.testing.engine
  "Runs a change's judgements through gumshoe.mutation against a stubbed
   cluster, for the test helpers built on it (gumshoe.testing.refusal,
   gumshoe.testing.prerequisites).

   `stubbed` replaces every way a command could start: a captured command
   of gumshoe.shell is answered by a function of its argv, and anything
   that function does not answer, a streamed or started command, and a
   launch through babashka.process or clojure.java.shell is recorded and
   throws, so nothing real runs. The kube context is pinned, so no
   kubeconfig is read either.

   `judge` makes one judgement of a change, as the engine makes it:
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
   Each returns {:verdict :refused|:proceeds|:done|:threw :reason ..}.

   The helpers rebind vars with with-redefs, so tests using them must not
   run concurrently with other tests that stub the same vars."
  (:require [babashka.process :as process]
            [briko.json :as briko-json]
            [briko.process.fake :as fake]
            [briko.text :as text]
            [clojure.java.shell :as java-shell]
            [clojure.string :as str]
            [gumshoe.change :as change]
            [gumshoe.flow :as flow]
            [gumshoe.kube-context :as kube-context]
            [gumshoe.kubectl :as kubectl]
            [gumshoe.mutation :as mutation]
            [gumshoe.shell :as shell]
            [gumshoe.testing.commands :as commands]
            [gumshoe.verify :as verify]))

;; ---------------------------------------------------------------------------
;; answers

(def unanswered
  "What a read that does not answer gets: kubectl could not reach the API
   server. Every reader takes it for a read that did not answer - a strict
   read throws, gumshoe.reads classifies it :unread - and none takes it for
   an absence."
  {:exit 1 :out ""
   :err "Unable to connect to the server: dial tcp 192.0.2.1:6443: i/o timeout"})

(def absent
  "The answer of a named `kubectl get --ignore-not-found` for an object that
   does not exist: a clean exit with no output. gumshoe.reads classifies it
   :absent."
  {:exit 0 :out "" :err ""})

(defn not-found
  "The answer of a named `kubectl get` without --ignore-not-found for an
   object of type that does not exist. The plain getters return nil for it,
   and a strict read does not throw."
  [type name]
  {:exit 1 :out ""
   :err (format "Error from server (NotFound): %s \"%s\" not found" type name)})

(def unmet
  "The reason a :precondition that returned false refuses with, in both
   judgements."
  mutation/unmet-before-confirmation)

(defn- result?
  "Whether answer is a ready-made process result, a map holding :exit."
  [answer]
  (and (map? answer) (contains? answer :exit)))

(defn answer
  "The process result a stubbed call returns for answer: a map holding
   :exit is taken as it is ({:exit :out :err}); a string is the output of a
   clean exit; anything else is encoded as JSON, the output of a clean exit
   (an object, a List)."
  [answer]
  (cond
    (result? answer) (merge {:out "" :err ""} answer)
    (string? answer) {:exit 0 :out answer :err ""}
    :else {:exit 0 :out (briko-json/write-string answer) :err ""}))

(defn answer-from
  "The process result cluster gives argv, or nil when nothing in it
   matches. cluster is a function of argv returning an answer (see
   answer) or nil, or a seq of [matcher answer] pairs, the first match
   winning."
  [cluster argv]
  (if (fn? cluster)
    (some-> (cluster argv) answer)
    (some (fn [[matches? a]] (when (matches? argv) (answer a))) cluster)))

(defn- raw?
  [argv]
  (boolean (some #{"--raw"} argv)))

(defn empty-cluster
  "What a cluster holding nothing answers argv, or nil when only a caller
   can say: every `kubectl get` of a type answers that nothing is there -
   NotFound for a named object, an empty List for a listing, no output for
   a get that ignores a missing object or prints names or a jsonpath
   (gumshoe.verify/answer :absent). A discovery read (`get --raw`) and
   every other command - `auth can-i`, ssh, a local tool - is nil, since
   what it answers is not an absence of objects."
  [argv]
  (let [argv (vec argv)
        get-at (.indexOf ^java.util.List argv "get")]
    (when (and (= "kubectl" (first argv)) (<= 0 get-at) (not (raw? argv)))
      (verify/answer :absent argv))))

(defn over-empty
  "A cluster that answers argv from cluster, the caller's answers (see
   answer-from), and every other `kubectl get` as empty-cluster does."
  [cluster]
  (fn [argv]
    (or (when cluster (answer-from cluster argv))
        (empty-cluster argv))))

;; ---------------------------------------------------------------------------
;; the stub

(defn argv-of
  "The argv of a stubbed call as a flat vector of strings, however the call
   nested its arguments."
  [args]
  (mapv str (flatten args)))

(defn- unstubbed!
  "Records argv as a call nothing answers and throws, so nothing real runs."
  [calls argv]
  (swap! calls update :unstubbed (fnil conj []) argv)
  (throw (ex-info (str "the test helper refuses to run a real command: "
                       (str/join " " argv))
                  {::unstubbed argv})))

(defn stubbed
  "Calls f with every process launch replaced and the kube context pinned
   to context. A captured command of gumshoe.shell is recorded under :all
   in the atom calls and answered by (respond argv), a process result; a
   nil response, a streamed or started command, and a launch through
   babashka.process or clojure.java.shell is recorded under :unstubbed and
   throws. The command is recorded before anything else happens, so a
   caller that catches the exception still leaves it in calls."
  [calls respond context f]
  (let [runner (fake/runner
                [[(constantly true)
                  (fn [argv opts]
                    (swap! calls update :all (fnil conj []) argv)
                    (commands/response
                     (if (commands/terminal? opts)
                       (unstubbed! calls argv)
                       (or (respond argv) (unstubbed! calls argv)))))]])
        refuse (fn [& args] (unstubbed! calls (argv-of (remove map? args))))]
    (with-redefs-fn {#'shell/start-alongside refuse
                     #'process/process refuse
                     #'process/shell refuse
                     #'process/sh refuse
                     #'java-shell/sh refuse
                     #'kubectl/resource-kinds-cache (#'kubectl/kinds-cache)}
      (fn []
        (binding [kube-context/*pinned* {:context context :cluster context :announce-as context}
                  kubectl/*read-cache* nil
                  shell/*runner* runner]
          (f))))))

;; ---------------------------------------------------------------------------
;; the judgements

(defn- plain
  "text as a string with its terminal escape sequences removed
   (briko.text/strip-escapes)."
  [text]
  (text/strip-escapes text))

(def ^:private unread-prefix "could not read what the change rests on - ")

(defn reason-shape
  "A reason as a failure compares it: the one message of a reason that
   names one as that string, several as their vector, anything else as it
   is."
  [why]
  (let [messages (when (or (string? why) (sequential? why)) (change/refusal-messages why))]
    (cond
      (nil? messages) why
      (= 1 (count messages)) (first messages)
      :else messages)))

(defn- printed-reason
  "The reason a run printed: the text after each \"refusing: \" (one
   string for one line, their vector for several), else the line saying a
   :derive read did not answer, else nil."
  [text]
  (let [text (plain text)
        refusing (mapv (comp str/trim second) (re-seq #"(?m)refusing: (.*)$" text))]
    (or (when (seq refusing) (reason-shape refusing))
        (some->> (re-find (re-pattern (str "(?m)" (java.util.regex.Pattern/quote unread-prefix) "(.*)$")) text)
                 second str/trim (str unread-prefix)))))

(defn- printed
  "[what f returned, what it printed to *out* and *err*], or [::threw e]."
  [f]
  (let [[result chunks] (try (mutation/held f)
                             (catch Throwable e [[::threw e] nil]))]
    [result (apply str (map second chunks))]))

(defn- threw?
  [result]
  (and (vector? result) (= ::threw (first result))))

(defn- judge-before
  "The judgement before the confirmation, as prejudge makes it."
  [spec {:keys [target opts]}]
  (let [[result text] (printed #(mutation/prejudge spec target opts nil))
        {:keys [refusal unread done cache]} (when (map? result) result)]
    (cond
      (threw? result) {:verdict :threw :reason (ex-message (second result))}
      refusal {:verdict :refused :reason (reason-shape refusal)}
      unread {:verdict :refused :reason (str unread-prefix unread)}
      done {:verdict :done}
      cache {:verdict :proceeds}
      :else {:verdict :refused :reason (or (printed-reason text) (str/trim (plain text)))})))

(defn- attempt-post-checks!
  "Attempts every well-formed post-check once, as gumshoe.verify attempts
   it, so the reads it makes are made; what each concluded is not judged."
  [post-checks]
  (doseq [post-check post-checks
          :when (verify/well-formed? post-check)]
    (verify/attempt (verify/check-of post-check))))

(defn- judge-after
  "The judgement after the confirmation, as run-on! makes it for a change
   whose confirmation was given: the :precondition thunk the engine hands
   gumshoe.flow, called once, with nothing asked, announced or applied.
   With :post-checks? the stand-in also attempts each post-check once
   after a precondition that held, so their reads are made."
  [spec {:keys [target opts post-checks?]}]
  (let [reached (atom nil)
        stand-in (fn [{:keys [precondition post-checks]}]
                   (let [[ok? text] (printed #(if precondition (precondition) true))]
                     (reset! reached {:ok? ok? :text text})
                     (when (and post-checks? (true? ok?))
                       (printed #(attempt-post-checks! post-checks)))
                     true))
        [result text] (with-redefs [flow/change! stand-in]
                        (printed #(mutation/run-on! (assoc spec :confirmed? true) target opts nil)))
        {:keys [ok?] judged :text} @reached]
    (cond
      (threw? ok?) {:verdict :threw :reason (ex-message (second ok?))}
      (threw? result) {:verdict :threw :reason (ex-message (second result))}
      @reached (if ok?
                 {:verdict :proceeds}
                 {:verdict :refused :reason (or (printed-reason judged) unmet)})
      result {:verdict :done}
      :else {:verdict :refused :reason (or (printed-reason text) (str/trim (plain text)))})))

(def phases
  "The judgements judge makes, in the order a run makes them."
  [:before :after])

(def phase-words
  "How a failure names each judgement."
  {:before "before the confirmation" :after "after the confirmation"})

(defn judge
  "One judgement of spec, :before or :after the confirmation (see the
   namespace doc), with every command answered by (respond argv) and
   recorded in the atom calls. scenario holds :target, the pick as the
   change's select would hand it, :opts, the parsed flags, :context, the
   kube context the run is pinned to, and :post-checks? (see
   judge-after)."
  [spec scenario phase respond calls]
  (stubbed calls respond (:context scenario)
           #(case phase
              :before (judge-before spec scenario)
              :after (judge-after spec scenario))))

(defn unstubbed-failures
  "One sentence per distinct command among argvs that nothing answered."
  [argvs]
  (for [argv (distinct argvs)]
    (format "a real command was attempted and refused: %s - answer it in :cluster, or it would reach a live system"
            (str/join " " argv))))
