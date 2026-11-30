;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns gumshoe.shell
  "Runs gumshoe's child processes through briko.process, in the execution
   styles books need.

   These never throw, except on a cancelled thread (see capture) and inside
   gumshoe.offline/forbidding, where every launch below refuses before it
   starts anything. A program that cannot be launched (a missing tool, a
   permission error) becomes a result with exit 127 and the reason in :err,
   so every caller's exit-code and empty-output handling keeps working
   instead of crashing with a stack trace.

   A book must also always return. A captured command - a probe gathering data
   to report - is bounded by *timeout-ms*: if the tool or the network wedges it
   is killed and surfaced as a non-zero exit, never an endless hang. Captured
   commands run through briko.process, which reads the output through named
   pipes, so a command counts as finished only once it has exited and every
   process holding its stdout or stderr has closed it: a background child left
   holding the output makes the command a timeout, every time, and is killed
   with it. Streaming commands (run-with-output, run-attributed) and prompts
   (capture-line) are exempt: those are the deliberately long-running,
   interactive foreground operations - a port-forward, an ssh session, a
   shared upterm terminal, a person answering - and must run until the
   operator ends them.

   Every child - captured, streamed, prompting, piped or started alongside -
   runs through *runner*, so a test scripts all of them with one
   briko.process.fake runner, and starts with child-env on top of our own
   environment, so kubectl never reads the operator's kuberc: a plan the
   operator confirmed is the command that runs. Spawning anywhere else would
   skip both; spawn through this namespace (start-alongside for a child that
   runs beside the caller, such as a port-forward), or hand a briko brick
   child-runner. Every child still running when the JVM shuts down, also on
   SIGTERM or SIGHUP, is stopped by briko.process's shutdown hook.

   A warning a child writes to stderr belongs to the step that ran it. Inside
   collecting-warnings every captured command hands its warnings
   (gumshoe.child-output) to the collection, and run-attributed holds them
   back from its live stderr, so the caller shows them under its own line
   once the step is done."
  (:require [briko.process :as briko]
            [briko.shell :as briko-shell]
            [clojure.string :as str]
            [gumshoe.child-output :as child-output]
            [gumshoe.offline :as offline]))

(def child-env
  "Environment every child process gets on top of ours, winning over the
   operator's own values and over a caller's extra environment.

   KUBERC=off makes kubectl skip both the file KUBERC names and
   ~/.kube/kuberc (kubectl's pkg/kuberc LoadKuberc, from kubectl 1.33). A
   kuberc can alias commands and default flags such as delete's
   --interactive, --force or --grace-period=0, so with it the command a book
   printed and the operator confirmed is not the command kubectl runs, and an
   interactive default makes an unattended delete hang on a prompt. kubectl
   plugins (kubectl-cnpg), and kubectl started by another tool or a shell,
   inherit it. An older kubectl has no kuberc and ignores the variable. There
   is no opt-out: a book's command has to mean the same on every machine."
  {"KUBERC" "off"})

(defn- child-opts
  "opts with child-env merged over any :extra-env the caller gave."
  [opts]
  (update opts :extra-env merge child-env))

(def ^:dynamic *warnings*
  "nil, or an atom holding a vector of the warning lines the children started
   inside the current collecting-warnings wrote. Futures convey the binding,
   so a read issued concurrently for the step is collected for it too."
  nil)

(defn collecting-warnings
  "Calls f and returns {:value <what f returned> :warnings [<line> ...]}: the
   warnings every child started during f wrote, once each, in the order they
   arrived. A collection nested inside another keeps its warnings to itself,
   so each is shown under the innermost step that provoked it and only there."
  [f]
  (let [collected (atom [])
        value (binding [*warnings* collected] (f))]
    {:value value :warnings (into [] (distinct) @collected)}))

(defn- note-warnings!
  "Adds the warnings of a captured child's stderr to the collection, when one
   is bound. Outside any collection they stay in the result's :err as before."
  [err]
  (when-let [collected *warnings*]
    (when (string? err)
      (when-let [found (seq (:warnings (child-output/split-stderr err)))]
        (swap! collected into found)))))

(def ^:dynamic *runner*
  "The briko.process/Runner every child of this namespace runs through -
   captured, streamed (run-with-output, run-attributed), prompting
   (capture-line), piped (pipe-to!) or started alongside: nil, the
   default, is briko.process/local-runner, which starts real programs. A
   test binds a scripted runner (briko.process.fake, or
   gumshoe.testing.commands/answering) with with-runner, so the commands
   of the code under test - every kubectl read and every effect included -
   are answered by the script, and futures started inside convey the binding to concurrent
   reads. The runner sits behind gumshoe.offline and the interrupt check,
   and its results go through the same recording, warning collection and
   failure mapping as real ones.

   It is a binding rather than an argument because kubectl, ssh and the
   other readers are called by books and casebooks without any context to
   carry it in; the binding is the scope of one run or one test."
  nil)

(defmacro with-runner
  "Evaluates body with every child of gumshoe.shell running through
   runner, a briko.process/Runner (see *runner*)."
  [runner & body]
  `(binding [*runner* ~runner] ~@body))

(defrecord ^:private ChildRunner [inner]
  briko/Runner
  (-run [_ argv opts]
    (offline/check! argv)
    (briko/-run inner argv (child-opts opts)))
  (-start [_ argv opts]
    (offline/check! argv)
    (briko/-start inner argv (child-opts opts))))

(defn child-runner
  "A briko.process/Runner for a program a briko brick starts on gumshoe's
   behalf, such as briko.finder's fzf: it refuses under
   gumshoe.offline/forbidding, applies child-env, so a preview's kubectl
   reads no kuberc either, and hands the call on to *runner* (the local
   one when none is bound)."
  []
  (->ChildRunner (or *runner* briko/local-runner)))

(def ^:dynamic *timeout-ms*
  "Upper bound in milliseconds on any single captured command. The default is
   generous so ordinary queries never cancel early; it exists to guarantee a
   wedged tool or a dead network can not hang a book forever. Bind it tighter
   around a probe that should fail fast (a reachability ping), or to nil to run
   a genuinely long captured command unbounded."
  180000)

(def ^:private launch-prefix "could not run the program: ")

(defn- launch-failure
  "The result of a command that could not be launched: exit 127, the
   shell's own convention for 'command not found', with the command and
   the exception's reason in :err."
  [args exception]
  {:exit 127
   :out ""
   :err (format "could not run '%s': %s"
                (str/join " " (map str (flatten args)))
                (or (ex-message exception) (.getName (class exception))))})

(defn- timeout-failure
  "The result of a command stopped at its deadline of ms milliseconds:
   exit 124, coreutils timeout's convention for 'killed on deadline'."
  [args ms]
  {:exit 124
   :out ""
   :err (format "'%s' did not finish within %dms and was stopped"
                (str/join " " (map str (flatten args))) ms)})

;; Every external command a book runs is recorded here, so a book can offer a
;; reproducer: the exact CLI calls that produced what the operator just saw.
;; Secrets never travel in arguments (they go via the environment), so the
;; recorded command lines are safe to keep and replay.
(def ^:private recorded (atom []))

(defn recording
  "The command lines run so far this process, in order."
  []
  @recorded)

(defn quote-token
  "Quotes one token for a POSIX shell, so the shell reads it back as exactly one
   argument (briko.shell/quote-sh-if-needed). Tokens that need no quoting are
   passed through, so a recorded reproducer stays readable. A token is printed
   with str first; one holding NUL is refused, since no argv can carry it."
  [token]
  (briko-shell/quote-sh-if-needed (str token)))

(defn replay-preamble
  "Shell lines that give a replayed recording the same child-env the run had,
   so a reproducer an operator runs by hand is not changed by their kuberc
   either. One export per variable, ahead of the commands."
  []
  (str/join (for [[k v] (sort child-env)] (str "export " k "=" (quote-token v) "\n"))))

(defn- record!
  "Records the command as a line sh replays with the same argv: a jsonpath
   template or a message carries spaces, quotes and globs."
  [args]
  (swap! recorded conj (str/join " " (map quote-token (flatten args)))))

(defn- refuse-when-interrupted!
  "Throws when the current thread was interrupted, keeping its interrupt flag,
   so a cancelled collector or post-check starts no further command."
  [args]
  (when (.isInterrupted (Thread/currentThread))
    (throw (InterruptedException.
            (format "not running '%s': the thread was cancelled"
                    (str/join " " (map str (flatten args))))))))

(def max-out-bytes
  "The most stdout a captured command keeps: 256 MiB, far above the largest
   listing a cluster answers, so the bound only stops a runaway program from
   exhausting memory. Output past it is read and dropped, and the command
   answers exit 125 with the reason in :err, so a cut listing is never read
   as a whole one."
  (* 256 1024 1024))

(def max-err-bytes
  "The most stderr a captured command keeps: its first 4 MiB."
  (* 4 1024 1024))

(defn- argv-of
  "args, flattened, as the argv of strings briko.process runs."
  [args]
  (mapv str (flatten args)))

(defn- run-program
  "briko.process/run of argv with opts, child-env merged into its
   :extra-env, through *runner*; a briko.process refusal (an argv holding
   NUL, say) is answered as a program that could not be launched."
  [argv opts]
  (try
    (briko/run argv (assoc opts
                           :extra-env (:extra-env (child-opts opts))
                           :runner *runner*))
    (catch clojure.lang.ExceptionInfo e
      (if (briko/refusal? e)
        {:exit 127 :launched? false :err (ex-message e)}
        (throw e)))))

(defn- not-launched
  "The result of args, a command briko.process could not launch, its
   reason err in launch-failure's words."
  [args err]
  (launch-failure args (Exception. (let [err (str err)]
                                     (if (str/starts-with? err launch-prefix)
                                       (subs err (count launch-prefix))
                                       err)))))

(defn- briko-options
  "briko.process/run's options for a capture with babashka.process-style opts
   (:in, :extra-env), bounded by *timeout-ms*, or by nothing when it is nil,
   run through *runner* and stopped by briko's shutdown hook should the JVM
   end on SIGTERM or SIGHUP while it runs."
  [opts]
  (cond-> {:timeout-ms (or *timeout-ms* :none)
           :extra-env (or (:extra-env opts) {})
           :max-out-bytes max-out-bytes
           :max-err-bytes max-err-bytes
           :stop-on-exit? true}
    (some? (:in opts)) (assoc :in (:in opts))))

(defn- capture
  "Runs a command capturing its output through briko.process/run, bounded by
   *timeout-ms*. On expiry the whole process tree, and every process still
   holding the command's output, is killed and a timeout result is returned,
   so a caller waiting on data always gets an answer. A nil bound runs
   unbounded. stdin carries :in, or is closed at once, so a command that
   reads it sees end of file instead of waiting for the deadline.

   A thread interrupted while it waits - a collector or a post-check whose
   deadline cancelled it - destroys the process tree and rethrows the
   InterruptedException with the interrupt flag set, so the cancelled work
   stops instead of reading the interrupt as a failed launch and running its
   next command. While it runs the command is registered with
   briko.process's shutdown hook (:stop-on-exit?), so a JVM ended by
   SIGTERM or SIGHUP stops it too.

   Only a command that started is recorded: one refused on a cancelled
   thread, or one that could not be launched, contributed nothing to what the
   operator saw, and the reproducer would replay it as if it had.

   The result is {:exit :out :err}: 127 when the program could not be
   launched, 124 at the deadline, 125 when stdout outgrew max-out-bytes, the
   program's own exit otherwise."
  [opts args]
  (offline/check! args)
  (refuse-when-interrupted! args)
  (let [argv (argv-of args)
        {:keys [exit out err launched? timed-out? out-truncated?]} (run-program argv (briko-options opts))]
    (cond
      (not launched?)
      (not-launched args err)

      timed-out?
      (do (record! args)
          (timeout-failure args *timeout-ms*))

      out-truncated?
      (do (record! args)
          (note-warnings! err)
          {:exit 125
           :out ""
           :err (str err (when-not (str/blank? err) "\n")
                     (format "'%s' wrote more than %d bytes to stdout; its output was dropped"
                             (str/join " " argv) max-out-bytes))})

      :else
      (do (record! args)
          (note-warnings! err)
          {:exit exit :out out :err err}))))

(defn start-alongside
  "Starts argv to run alongside the caller through briko.process/start, with
   child-env applied, and returns its handle for briko.process's alive?,
   output, wait-ready and close. opts are start's options; :extra-env is
   merged under child-env. The program is started by *runner* and stopped
   when the JVM shuts down, also on SIGTERM or SIGHUP, unless it was closed
   before. Does not throw when the program cannot be launched: the handle
   answers :launched? false with the reason in the :err of its output.
   Records nothing."
  [argv opts]
  (offline/check! argv)
  (briko/start (mapv str argv) (assoc (child-opts opts) :runner *runner*)))

(defn execute
  "Runs a command capturing stdout/stderr. Returns the full process map."
  [& args]
  (capture {:out :string :err :string :continue true} args))

(defn execute-with-stdin
  "Runs a command with the given string as stdin, capturing stdout/stderr."
  [input & args]
  (capture {:in input :out :string :err :string :continue true} args))

(defn execute-env
  "Like execute, with extra environment variables."
  [env & args]
  (capture {:out :string :err :string :continue true :extra-env env} args))

(defn stdout-of
  "The trimmed stdout of the captured command args, \"\" when it wrote
   nothing or could not run."
  [& args]
  (-> (apply execute args) :out str str/trim))

(defn exit-code-of
  "The exit of the captured command args (127 when it could not run, 124
   at the deadline)."
  [& args]
  (:exit (apply execute args)))

(def stop-grace-ms
  "How long a child that runs until the operator ends it has, once the JVM
   ends first, between SIGTERM and SIGKILL: enough for kubectl, ssh or a
   shell trap to clean up, short enough that the exit does not hang."
  5000)

(def ^:private terminal-options
  "briko.process/run's options for a child that runs until the operator
   ends it: stdin from our own, no deadline, and stopped by briko.process's
   shutdown hook should the JVM end first, with SIGTERM and stop-grace-ms
   before SIGKILL."
  {:in :inherit
   :timeout-ms :none
   :stop-on-exit? true
   :stop-grace-ms stop-grace-ms})

(defn- stream
  "Runs args with stdin, stdout and stderr the terminal's, never bounded,
   with extra-env under child-env, and returns its exit. A launch failure
   has no output channel of its own, so its reason is printed on stderr."
  [extra-env args]
  (offline/check! args)
  (record! args)
  (let [{:keys [exit launched? err]} (run-program (argv-of args)
                                                  (assoc terminal-options
                                                         :out :inherit
                                                         :err :inherit
                                                         :extra-env (or extra-env {})))]
    (if launched?
      exit
      (let [{:keys [exit err]} (not-launched args err)]
        (binding [*out* *err*] (println err))
        exit))))

(defn run-with-output
  "Runs a command streaming its output to the terminal. Returns the exit code.
   Never times out - use this for long-running foreground work (port-forwards,
   ssh sessions, shared terminals) that must run until the operator ends it."
  [& args]
  (stream nil args))

(defn run-with-output-env
  "Like run-with-output, with extra environment variables - for secrets that
   must not appear in the process arguments."
  [env & args]
  (stream env args))

;; --- streaming with attributed warnings ------------------------------------

(defn- line-break?
  "Whether the char c ends a line."
  [c] (or (= c \newline) (= c \return)))

(defn stderr-relay
  "A relay of a child's stderr to out, fed piece by piece as the text
   arrives: {:feed! (fn [text]) :finish! (fn [] -> warnings)}. With hold?
   it holds back the lines child-output names warnings and finish!
   returns their text; every other line is written character by character
   as soon as its beginning can no longer be a warning
   (child-output/line-start), so a progress line or a prompt without a
   line ending shows at once, and only a line that begins like a warning
   waits for its end. A held line that turns out not to be a warning is
   written then. Without hold? everything is written as it arrives.
   finish! writes or collects what is still held at the end of the
   stream. Both are called from one thread at a time."
  [^java.io.Writer out hold?]
  (let [pending (StringBuilder.)
        warnings (transient [])
        mode (volatile! (if hold? :deciding :pass))
        emit! (fn [^CharSequence s] (.write out (str s)))]
    {:feed!
     (fn [^String text]
       (dotimes [i (.length text)]
         (let [c (.charAt text i)]
           (vreset! mode
                    (case @mode
                      :pass (do (.write out (int c))
                                (if (and hold? (line-break? c)) :deciding :pass))
                      :hold (if (= c \newline)
                              (let [held (str pending)]
                                (.setLength pending 0)
                                (if (child-output/warning-line? held)
                                  (conj! warnings (child-output/warning-text held))
                                  (emit! (str held c)))
                                :deciding)
                              (do (.append pending c) :hold))
                      :deciding (if (line-break? c)
                                  (do (emit! (str pending c))
                                      (.setLength pending 0)
                                      :deciding)
                                  (do (.append pending c)
                                      (case (child-output/line-start (str pending))
                                        :warning :hold
                                        :undecided :deciding
                                        :other (do (emit! pending)
                                                   (.setLength pending 0)
                                                   :pass))))))))
       (.flush out))
     :finish!
     (fn []
       (when (pos? (.length pending))
         (let [held (str pending)]
           (.setLength pending 0)
           (if (and (= :hold @mode) (child-output/warning-line? held))
             (conj! warnings (child-output/warning-text held))
             (emit! held))))
       (.flush out)
       (persistent! warnings))}))

(defn relay-stderr
  "Copies a child's stderr from reader to out as it arrives through
   stderr-relay, holding back warnings when hold? is true, and returns
   those warnings at the end of the stream."
  [^java.io.Reader reader ^java.io.Writer out hold?]
  (let [{:keys [feed! finish!]} (stderr-relay out hold?)
        buf (char-array 4096)]
    (loop []
      (let [n (.read reader buf)]
        (when-not (neg? n)
          (feed! (String. buf 0 n))
          (recur))))
    (finish!)))

(defn run-attributed
  "Runs a command as run-with-output does - stdin and stdout stay the
   terminal's, it is never bounded, and it returns the exit code - except
   that its stderr is relayed through stderr-relay as it arrives. Inside
   collecting-warnings the warning lines are held back and collected for
   the caller to show under its step; everything else on stderr, a
   failure's full message included, still reaches our stderr live.
   Outside a collection nothing is held back.

   A child that needs stderr to be a terminal - an interactive shell, a
   prompt drawn on stderr - must run through run-with-output instead."
  [& args]
  (offline/check! args)
  (refuse-when-interrupted! args)
  (let [collected *warnings*
        {:keys [feed! finish!]} (stderr-relay *err* (some? collected))
        {:keys [exit launched? err]} (run-program (argv-of args)
                                                  (assoc terminal-options
                                                         :out :inherit
                                                         :max-err-bytes 0
                                                         :on-err-text feed!
                                                         :on-start (fn [_] (record! args))))]
    (if launched?
      (let [found (finish!)]
        (when (and collected (seq found)) (swap! collected into found))
        exit)
      (let [{:keys [exit err]} (not-launched args err)]
        (binding [*out* *err*] (println err))
        exit))))

(defn capture-line
  "Runs an interactive prompt tool - gum, which renders its widget to stderr and
   writes the entered value to stdout - capturing only stdout so the value comes
   back while the widget and the keyboard stay on the terminal. Never bounded: a
   person is answering. Returns the trimmed value, or nil on any trouble."
  [& args]
  (offline/check! args)
  (record! args)
  (try
    (let [{:keys [out launched?]} (run-program (argv-of args) (assoc terminal-options :err :inherit))]
      (when launched?
        (not-empty (str/trim (str out)))))
    (catch InterruptedException _
      (.interrupt (Thread/currentThread))
      nil)
    (catch Exception _ nil)))

(def pipe-timeout-ms
  "How long pipe-to! lets its command run."
  3000)

(defn pipe-to!
  "Feeds input to a command's stdin, bounded by pipe-timeout-ms, and
   discards whatever it writes. Clipboard tools daemonize: wl-copy forks a
   process that serves the selection until it is replaced, long after the
   parent exits. A captured pipe would hold that output open, and an
   inherited one hands the daemon our own stdout - which keeps the write
   end of `gumshoe | tee` open after we are done, so the reader never sees
   EOF and the pipeline hangs. Discarded output goes to the null device,
   which belongs to neither, so the run ends with the command. Returns the
   exit code (non-zero on any trouble, 124 past the deadline); this is
   best-effort plumbing and never throws."
  [input & args]
  (offline/check! args)
  (try
    (:exit (run-program (argv-of args) {:in (if (bytes? input) input (str input))
                                        :out :discard
                                        :err :discard
                                        :timeout-ms pipe-timeout-ms}))
    (catch InterruptedException _
      (.interrupt (Thread/currentThread))
      1)
    (catch Exception _ 1)))
