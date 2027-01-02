;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns gumshoe.shell-test
  (:require [babashka.process :as process]
            [briko.exit :as exit]
            [briko.process.fake :as fake]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [gumshoe.offline :as offline]
            [gumshoe.shell :as shell]))

(deftest a-bound-runner-answers-every-captured-command
  (let [runner (fake/runner [[["kubectl" "get" "pods"] {:out "pod/a\n" :err "Warning: deprecated\n"}]
                             [["false"] {:exit 1}]
                             [["sleepy"] (fake/timed-out)]
                             [["missing"] (fake/not-launched "could not run the program: not found")]
                             [["chatty"] {:out "x" :out-truncated? true}]])]
    (shell/with-runner runner
      (is (= {:exit 0 :out "pod/a\n" :err "Warning: deprecated\n"} (shell/execute "kubectl" "get" "pods")))
      (is (= "pod/a" (shell/stdout-of "kubectl" ["get" "pods"])) "args are flattened before the runner sees them")
      (is (= 1 (shell/exit-code-of "false")))
      (testing "the runner's results go through the same failure mapping as real ones"
        (is (= 124 (:exit (shell/execute "sleepy"))))
        (let [{:keys [exit err]} (shell/execute "missing")]
          (is (= 127 exit))
          (is (= "could not run 'missing': not found" err)))
        (is (= 125 (:exit (shell/execute "chatty"))))))
    (is (= [["kubectl" "get" "pods"] ["kubectl" "get" "pods"] ["false"] ["sleepy"] ["missing"] ["chatty"]]
           (mapv :argv (fake/calls runner))))
    (testing "every capture is stopped by briko's shutdown hook and carries child-env"
      (is (every? (comp :stop-on-exit? :opts) (fake/calls runner)))
      (is (every? #(= "off" (get-in % [:opts :extra-env "KUBERC"])) (fake/calls runner))))))

(deftest a-runner-sees-the-stdin-and-the-environment-of-the-call
  (let [runner (fake/runner [[(constantly true) {}]])]
    (shell/with-runner runner
      (shell/execute-with-stdin "{}" "kubectl" "apply" "-f" "-")
      (shell/execute-env {"PGPASSWORD" "pw"} "psql"))
    (let [[apply-call psql-call] (fake/calls runner)]
      (is (= "{}" (get-in apply-call [:opts :in])))
      (is (= {"KUBERC" "off" "PGPASSWORD" "pw"} (get-in psql-call [:opts :extra-env]))))))

(deftest a-bound-runner-stays-behind-the-offline-guard-and-the-recording
  (let [runner (fake/runner [[(constantly true) {}]])]
    (shell/with-runner runner
      (is (offline/forbidden? (try (offline/forbidding "a pure phase" #(shell/execute "kubectl" "get" "pods"))
                                   (catch clojure.lang.ExceptionInfo e e))))
      (is (empty? (fake/calls runner)) "a refused command never reaches the runner")
      (shell/execute "echo" "recorded-by-the-runner-test"))
    (is (some #(str/includes? % "recorded-by-the-runner-test") (shell/recording)))))

(deftest an-unscripted-command-fails-loudly
  (shell/with-runner (fake/runner [])
    (is (thrown? clojure.lang.ExceptionInfo (shell/execute "kubectl" "version"))
        "a command the script forgot is not turned into an exit 127")))

(deftest capture-basics-test
  (testing "a normal command returns its output and a zero exit"
    (let [r (shell/execute "echo" "hello")]
      (is (= 0 (:exit r)))
      (is (= "hello" (clojure.string/trim (:out r))))))
  (testing "stdout-of trims, exit-code-of reports the code"
    (is (= "hello" (shell/stdout-of "echo" "hello")))
    (is (= 0 (shell/exit-code-of "true")))
    (is (= 1 (shell/exit-code-of "false"))))
  (testing "a missing binary is a non-zero exit, never a thrown stack trace"
    (is (= 127 (:exit (shell/execute "this-binary-does-not-exist-xyz"))))))

(defn- alive?
  "True when the process with pid is still running."
  [pid]
  (let [handle (java.lang.ProcessHandle/of (long pid))]
    (and (.isPresent handle) (.isAlive (.get handle)))))

(defn- wait-for
  "Polls (f) every 50ms for up to ms; its last value."
  [ms f]
  (let [deadline (+ (System/currentTimeMillis) ms)]
    (loop []
      (let [v (f)]
        (if (or v (> (System/currentTimeMillis) deadline))
          v
          (do (Thread/sleep 50) (recur)))))))

(deftest capture-always-returns-test
  (testing "a captured command that would hang is stopped at the deadline"
    (binding [shell/*timeout-ms* 500]
      (let [r (shell/execute "sleep" "30")]
        (is (= 124 (:exit r)))
        (is (clojure.string/includes? (:err r) "did not finish")))))
  (testing "the process tree of a command stopped at the deadline is gone"
    (let [pids (java.io.File/createTempFile "gumshoe-shell-pids" ".txt")]
      (try
        (binding [shell/*timeout-ms* 500]
          (is (= 124 (:exit (shell/execute "sh" "-c" (str "sleep 31 & echo $$ $! > " pids "; wait"))))))
        (let [ids (map parse-long (re-seq #"\d+" (slurp pids)))]
          (is (= 2 (count ids)) "the shell and its sleep both recorded their pid")
          (is (wait-for 5000 #(not-any? alive? ids))
              "a timed-out command and its children are stopped, not left running untracked")
          (doseq [id ids :when (alive? id)]
            (.destroyForcibly (.get (java.lang.ProcessHandle/of (long id))))))
        (finally (.delete pids)))))
  (testing "a command that finishes within the deadline is untouched"
    (binding [shell/*timeout-ms* 5000]
      (is (= 0 (:exit (shell/execute "echo" "quick"))))))
  (testing "a nil bound runs unbounded (the escape hatch for long captures)"
    (binding [shell/*timeout-ms* nil]
      (is (= 0 (:exit (shell/execute "echo" "unbounded")))))))

(deftest pipe-to-feeds-stdin-and-reports-the-exit-test
  (testing "the input reaches the command"
    (is (zero? (shell/pipe-to! "hello" "sh" "-c" "read line; test \"$line\" = hello"))))
  (testing "a command that rejects the input reports non-zero"
    (is (pos? (shell/pipe-to! "nope" "sh" "-c" "read line; test \"$line\" = hello"))))
  (testing "a missing binary is an exit code, never a thrown stack trace"
    (is (pos? (shell/pipe-to! "x" "this-binary-does-not-exist-xyz")))))

(deftest pipe-to-does-not-hand-our-stdout-to-a-daemon-test
  (testing "a reader of our stdout sees EOF even when the child outlives us"
    ;; A clipboard tool forks a server that lives on after the parent exits.
    ;; Inheriting our stdout hands that server the write end of `gumshoe | tee`,
    ;; which then never sees EOF. Run it for real in a child whose output we
    ;; read to the end: the read returns only if nothing else holds the pipe.
    (let [script (str "(require '[gumshoe.shell :as shell])"
                      "(shell/pipe-to! \"x\" \"sh\" \"-c\" \"(sleep 20) & exit 0\")"
                      "(println \"parent-done\")")
          proc (process/process {:out :string :err :string :continue true}
                                "bb" "-cp" (System/getProperty "java.class.path") "-e" script)
          result (deref (future @proc) 15000 ::timeout)]
      (when (= ::timeout result) (process/destroy-tree proc))
      (is (not= ::timeout result)
          "reading the child's stdout to EOF must not wait on the daemon it spawned")
      (is (clojure.string/includes? (str (:out result)) "parent-done")))))

(deftest pipe-to-gives-up-on-a-command-that-never-exits-test
  (let [started (System/currentTimeMillis)
        code (shell/pipe-to! "x" "sleep" "30")
        elapsed (- (System/currentTimeMillis) started)]
    (is (pos? code))
    (is (< elapsed 10000) "the deadline bounds the wait rather than freezing the caller")))

(deftest a-detached-child-holding-the-output-makes-a-timeout-every-time-test
  ;; The program exits at once while a background child keeps its stdout
  ;; open. A JDK process pipe reaches end of file when the program exits,
  ;; unless the reading thread is already blocked in read, so reading
  ;; through it answers either exit 0 or the deadline depending on timing,
  ;; and leaves the child running either way. Through briko.process the
  ;; answer is the deadline on every run, and the child is killed.
  (dotimes [_ 5]
    (let [pids (java.io.File/createTempFile "gumshoe-shell-holder" ".txt")]
      (try
        (let [r (binding [shell/*timeout-ms* 1000]
                  (shell/execute "sh" "-c" (str "echo early; sleep 30 & echo $! > " pids)))
              id (parse-long (clojure.string/trim (slurp pids)))]
          (is (= 124 (:exit r)) (pr-str r))
          (is (clojure.string/includes? (:err r) "did not finish"))
          (is (wait-for 5000 #(not (alive? id))) "the child holding the output is killed with the command")
          (when (alive? id)
            (.destroyForcibly (.get (java.lang.ProcessHandle/of (long id))))))
        (finally (.delete pids))))))

(deftest a-detached-child-that-lets-go-of-the-output-is-not-waited-for-test
  (let [r (binding [shell/*timeout-ms* 5000]
            (shell/execute "sh" "-c" "echo done; sleep 30 >/dev/null 2>&1 &"))]
    (is (= 0 (:exit r)))
    (is (= "done\n" (:out r)))))

(deftest a-captured-command-reads-end-of-file-on-stdin-test
  (testing "a command that reads stdin finishes instead of waiting for the deadline"
    (let [started (System/currentTimeMillis)
          r (binding [shell/*timeout-ms* 5000] (shell/execute "cat"))]
      (is (= 0 (:exit r)))
      (is (= "" (:out r)))
      (is (< (- (System/currentTimeMillis) started) 4000))))
  (testing "execute-with-stdin hands the command its input"
    (is (= "{}" (:out (shell/execute-with-stdin "{}" "cat"))))))

(deftest output-past-the-bound-is-a-failure-never-a-cut-listing-test
  (with-redefs [shell/max-out-bytes 1000]
    (let [r (shell/execute "sh" "-c" "head -c 5000 /dev/zero | tr '\\0' x")]
      (is (= 125 (:exit r)))
      (is (= "" (:out r)))
      (is (clojure.string/includes? (:err r) "more than 1000 bytes"))))
  (with-redefs [shell/max-out-bytes 1000]
    (is (= 0 (:exit (shell/execute "sh" "-c" "head -c 1000 /dev/zero | tr '\\0' x")))
        "output of exactly the bound is whole")))

(deftest a-missing-program-is-named-as-before-test
  (let [r (shell/execute "this-binary-does-not-exist-xyz" "--flag")]
    (is (= 127 (:exit r)))
    (is (clojure.string/starts-with? (:err r) "could not run 'this-binary-does-not-exist-xyz --flag': ") (:err r))))

(deftest a-child-that-runs-until-the-operator-ends-it-is-stopped-with-the-jvm
  (let [runner (fake/runner [[(constantly true) {}]])]
    (shell/with-runner runner
      (binding [*err* (java.io.StringWriter.)]
        (shell/run-with-output "ssh" "host")
        (shell/run-with-output-env {"A" "b"} "kubectl" "port-forward" "svc/s" "1:1")
        (shell/run-attributed "kubectl" "drain" "node/n")
        (shell/capture-line "gum" "input")))
    (is (= 4 (count (fake/calls runner))))
    (doseq [{:keys [argv opts]} (fake/calls runner)]
      (testing (str/join " " argv)
        (is (= :inherit (:in opts)) "stdin stays the terminal's")
        (is (= :none (:timeout-ms opts)) "never bounded")
        (is (true? (:stop-on-exit? opts)) "stopped by briko.process's shutdown hook")
        (is (= shell/stop-grace-ms (:stop-grace-ms opts)) "with SIGTERM and a grace before SIGKILL")))))

(deftest a-streamed-child-leaves-nothing-registered-with-exit
  (let [before (count (exit/registered))]
    (binding [*err* (java.io.StringWriter.)]
      (is (zero? (shell/run-attributed "sh" "-c" "true")))
      (is (zero? (shell/run-with-output "sh" "-c" "true")))
      (is (= 3 (shell/run-attributed "sh" "-c" "exit 3"))))
    (is (= before (count (exit/registered))))))

(deftest a-relayed-child-that-cannot-start-names-why-on-stderr
  (let [err (java.io.StringWriter.)
        exit (binding [*err* err] (shell/run-attributed "this-binary-does-not-exist-xyz" "--flag"))]
    (is (= 127 exit))
    (is (str/starts-with? (str err) "could not run 'this-binary-does-not-exist-xyz --flag': ") (str err))))

(deftest a-streamed-child-gets-sigterm-and-a-grace-when-we-are-terminated
  (let [dir (str (java.nio.file.Files/createTempDirectory "gumshoe-grace" (make-array java.nio.file.attribute.FileAttribute 0)))
        ready (str dir "/ready")
        cleaned (str dir "/cleaned")
        ;; The loop is counted, so the child ends by itself when nothing here
        ;; reaches it. Only the trap writes cleaned.
        child (str "trap 'echo cleaned > " cleaned "; exit 0' TERM; echo $$ > " ready
                   "; i=0; while [ $i -lt 60 ]; do sleep 1; i=$((i+1)); done")
        script (str "(require '[gumshoe.shell :as shell])"
                    "(shell/run-attributed \"sh\" \"-c\" " (pr-str child) ")")
        proc (process/process {:out :discard :err :discard :continue true}
                              "bb" "-cp" (System/getProperty "java.class.path") "-e" script)
        ;; The redirect creates ready before echo writes the pid into it.
        pid (wait-for 30000 #(when (.exists (java.io.File. ready)) (parse-long (str/trim (slurp ready)))))
        started (when pid (.orElse (java.lang.ProcessHandle/of (long pid)) nil))]
    (try
      (is (some? started) "the child started")
      (.destroy ^Process (:proc proc))
      (is (.waitFor ^Process (:proc proc) 15 java.util.concurrent.TimeUnit/SECONDS) "we ended")
      (is (= "cleaned\n" (when (.exists (java.io.File. cleaned)) (slurp cleaned)))
          "the child's TERM trap ran before it was killed")
      (finally
        (process/destroy-tree proc)
        ;; Once bb is dead the child is no longer in its tree.
        (when started (.destroyForcibly ^java.lang.ProcessHandle started))
        (run! #(.delete ^java.io.File %) (reverse (file-seq (java.io.File. dir))))))))
