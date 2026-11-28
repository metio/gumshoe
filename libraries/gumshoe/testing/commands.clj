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

   For a script keyed by exact argv, or one that needs other parts of a
   result (a timeout, a program that could not be launched), build a
   briko.process.fake runner directly."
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
   (script (fn [argv {:keys [in]}]
             (if (some? in) (apply with-input in argv) (apply f argv))))))

(defn answering-input
  "A runner answering every command with (apply f input argv), input what
   the command reads on stdin (the string execute-with-stdin hands it, nil
   for none)."
  [f]
  (script (fn [argv opts] (apply f (:in opts) argv))))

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

(defn commands
  "The argvs runner answered, in order."
  [runner]
  (mapv :argv (fake/calls runner)))
