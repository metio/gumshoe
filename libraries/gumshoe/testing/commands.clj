;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns gumshoe.testing.commands
  "Scripted runners for tests of code that runs commands through
   gumshoe.shell. A test binds one with gumshoe.shell/with-runner, and
   every captured command of the code under test - shell/execute,
   execute-env, execute-with-stdin, stdout-of, exit-code-of, so every
   kubectl and ssh read - is answered by the script instead of starting a
   program:

     (shell/with-runner (commands/answering (fn [& argv] {:exit 0 :out \"[]\"}))
       (kubectl/get-json \"ctx\" \"pods\"))

   The runners are briko.process.fake runners, so
   (briko.process.fake/calls runner) lists every command they answered,
   with the options gumshoe.shell ran it with. A script answers in
   gumshoe.shell/execute's result shape, {:exit :out :err}; the result
   the code under test sees goes through the same recording, warning
   collection, gumshoe.offline check and failure mapping as a real one.

   Streamed commands (run-with-output, run-attributed), prompts
   (capture-line) and piped commands (pipe-to!) run through the same
   runner, so a script answers them too; the exit is what they return, and
   a streamed command's :err reaches run-attributed's relay as a real
   child's would.
   terminal? tells the commands that keep the terminal from the captured
   ones, and streaming answers them apart from the rest.

   For a script keyed by exact argv, or one that needs other parts of a
   result (a timeout, a program that could not be launched), build a
   briko.process.fake runner directly.

   An ssh command carries its remote command as one argument, quoted for
   the remote login shell (gumshoe.ssh/ssh-args); ssh-remote splits it
   back into the words the remote program receives, so a script answers
   a remote command by its words."
  (:require [briko.process :as process]
            [briko.process.fake :as fake]
            [gumshoe.shell :as shell]))

(defn response
  "The briko.process.fake response for result, a map in
   gumshoe.shell/execute's result shape: its :exit, and its :out and :err
   as strings; a nil part is left out, so it answers as a program that
   exited 0 and wrote nothing there."
  [{:keys [exit out err]}]
  (cond-> {}
    (some? exit) (assoc :exit exit)
    (some? out) (assoc :out (str out))
    (some? err) (assoc :err (str err))))

(defn terminal?
  "Whether a call with options opts, as briko.process.fake/calls records
   them, keeps the terminal: a streamed command (run-with-output,
   run-attributed) or a prompt (capture-line), whose stdin is ours."
  [opts]
  (= :inherit (:in opts)))

(defn- input
  "What a command with options opts reads on stdin as gumshoe.shell hands
   it over: the string or bytes of execute-with-stdin or pipe-to!, nil for
   a command that reads nothing or reads the terminal."
  [opts]
  (when-not (terminal? opts) (:in opts)))

(defn- script
  "A runner answering every command with the response of (answer argv
   opts), a map in gumshoe.shell/execute's result shape."
  [answer]
  (fake/runner [[(constantly true) (fn [argv opts] (response (answer argv opts)))]]))

(defn answering
  "A runner answering every command with (apply f argv), argv the
   command's arguments as strings, f's answer a map in
   gumshoe.shell/execute's result shape. With with-input, a command that
   reads stdin (execute-with-stdin) is answered by
   (apply with-input input argv) instead."
  ([f]
   (script (fn [argv _] (apply f argv))))
  ([f with-input]
   (script (fn [argv opts]
             (if-some [in (input opts)] (apply with-input in argv) (apply f argv))))))

(defn streaming
  "A runner answering every command that keeps the terminal (terminal?)
   with (apply f argv) - an exit code, or a map in gumshoe.shell/execute's
   result shape - and handing every other command on to runner, a
   briko.process/Runner, or to briko.process/local-runner when it is nil.
   Bind it around the code under test with the runner the test already
   uses for its reads, (streaming f gumshoe.shell/*runner*), to stand in
   for every effect it streams."
  ([f] (streaming f nil))
  ([f runner]
   (let [effects (script (fn [argv _]
                           (let [answer (apply f argv)]
                             (if (map? answer) answer {:exit answer}))))
         others (or runner process/local-runner)]
     (reify process/Runner
       (-run [_ argv opts]
         (if (terminal? opts)
           (process/-run effects argv opts)
           (process/-run others argv opts)))
       (-start [_ argv opts]
         (process/-start others argv opts))))))

(defn answering-input
  "A runner answering every command with (apply f input argv), input what
   the command reads on stdin (the string execute-with-stdin hands it, nil
   for none)."
  [f]
  (script (fn [argv opts] (apply f (input opts) argv))))

(defn answering-env
  "A runner answering every command with (apply f env argv), env the extra
   environment the caller gave execute-env, without gumshoe.shell's
   child-env (nil for none)."
  [f]
  (script (fn [argv opts] (apply f (not-empty (apply dissoc (:extra-env opts) (keys shell/child-env))) argv))))

(defn substituting
  "A runner that runs every command for real, through
   briko.process/local-runner, with its argv replaced by (f argv): a
   test's own executable standing in for a tool, such as a script answering
   as kubectl would."
  [f]
  (reify process/Runner
    (-run [_ argv opts] (process/-run process/local-runner (f argv) opts))
    (-start [_ argv opts] (process/-start process/local-runner (f argv) opts))))

(defn shell-words
  "The words a POSIX shell splits line into, for a line written as
   briko.shell/command-line writes one: bare words and single-quoted words
   separated by spaces, '\\'' standing for a quote inside a quoted word,
   a backslash outside quotes taking the next character literally. Throws
   on a quote left open. Expands nothing, which is all a test of a line
   briko.shell quoted needs."
  [line]
  (loop [chars (seq line) words [] word nil quoted? false]
    (if-let [[c & more] chars]
      (cond
        quoted? (if (= \' c)
                  (recur more words word false)
                  (recur more words (str word c) true))
        (= \' c) (recur more words (str word) true)
        (= \\ c) (recur (rest more) words (str word (first more)) false)
        (= \space c) (recur more (cond-> words word (conj word)) nil false)
        :else (recur more words (str word c) false))
      (do (when quoted?
            (throw (ex-info "a single quote is left open" {:line line})))
          (cond-> words word (conj word))))))

(defn ssh-remote
  "[destination words] of an ssh argv as gumshoe.ssh/ssh-args assembles
   it: the destination after '--', and the remote command after it split
   by shell-words into the words the remote program receives. nil for an
   argv that is not ssh."
  [argv]
  (when (= "ssh" (first argv))
    (let [[destination command] (rest (drop-while #(not= "--" %) argv))]
      [destination (if command (shell-words command) [])])))

(defn words
  "The words of the program argv finally runs: for ssh, the remote
   command's words (ssh-remote), else argv itself. A script that looks
   for a word anywhere in a command, local or remote, reads these."
  [argv]
  (if-let [[_ remote] (ssh-remote argv)] remote (vec argv)))

(defn commands
  "The argvs runner answered, in order."
  [runner]
  (mapv :argv (fake/calls runner)))
