;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns gumshoe.commands-test
  (:require [babashka.fs :as fs]
            [briko.process :as process]
            [briko.process.fake :as fake]
            [briko.shell :as briko-shell]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [gumshoe.shell :as shell]
            [gumshoe.testing.commands :as commands]))

(deftest response-keeps-the-parts-of-an-execute-result
  (is (= {:exit 2 :out "a" :err "b"} (commands/response {:exit 2 :out "a" :err "b"})))
  (is (= {} (commands/response {:exit nil :out nil})))
  (is (= {:out "7"} (commands/response {:out 7})) "output that is no string is written as text"))

(deftest answering-answers-every-command-from-the-function
  (let [runner (commands/answering (fn [& argv] {:exit (count argv) :out (first argv)}))]
    (shell/with-runner runner
      (is (= {:exit 3 :out "kubectl" :err ""} (shell/execute "kubectl" "get" "pods")))
      (is (= "ssh" (shell/stdout-of "ssh" "host"))))
    (is (= [["kubectl" "get" "pods"] ["ssh" "host"]] (commands/commands runner)))))

(deftest answering-with-input-tells-the-commands-reading-stdin-apart
  (let [runner (commands/answering (fn [& _] {:out "plain"})
                                   (fn [input & argv] {:out (str input "|" (last argv))}))]
    (shell/with-runner runner
      (is (= "plain" (shell/stdout-of "kubectl" "get" "pods")))
      (is (= "{}|-" (:out (shell/execute-with-stdin "{}" "kubectl" "apply" "-f" "-")))))))

(deftest answering-input-and-env-hand-over-what-the-caller-gave
  (testing "the input of execute-with-stdin, nil for a plain execute"
    (shell/with-runner (commands/answering-input (fn [input & _] {:out (pr-str input)}))
      (is (= "\"x\"" (:out (shell/execute-with-stdin "x" "cat"))))
      (is (= "nil" (:out (shell/execute "cat"))))))
  (testing "the environment of execute-env without gumshoe's child-env"
    (shell/with-runner (commands/answering-env (fn [env & _] {:out (pr-str env)}))
      (is (= "{\"PGPASSWORD\" \"pw\"}" (:out (shell/execute-env {"PGPASSWORD" "pw"} "psql"))))
      (is (= "nil" (:out (shell/execute "psql")))))))

(deftest substituting-runs-the-replaced-command-for-real
  (shell/with-runner (commands/substituting (fn [argv] (assoc argv 0 "echo")))
    (is (= "hello" (shell/stdout-of "kubectl" "hello")))))

(deftest the-runners-are-briko-fakes
  (let [runner (commands/answering (fn [& _] {}))]
    (shell/with-runner runner (shell/execute "true"))
    (is (= [:run] (map :op (fake/calls runner))))))

(deftest shell-words-splits-a-quoted-line-back-into-its-words
  (is (= ["vtysh" "-c" "show evpn mac vni 4208"] (commands/shell-words "vtysh -c 'show evpn mac vni 4208'")))
  (is (= ["echo" "it's"] (commands/shell-words "echo 'it'\\''s'")))
  (is (= ["printf" ""] (commands/shell-words "printf ''")) "an empty quoted word is a word")
  (is (= ["a" "b"] (commands/shell-words "a  b")) "spaces between words are no words")
  (is (= ["a b"] (commands/shell-words "a\\ b")) "a backslash keeps the next character")
  (is (= [] (commands/shell-words "")))
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"left open" (commands/shell-words "echo 'open"))))

(def ^:private word
  "Words a remote command may carry: printable ASCII, the shell's own
   characters among them, and a line break."
  (gen/fmap str/join (gen/vector (gen/frequency [[8 gen/char-ascii] [1 (gen/return \newline)] [1 (gen/return \')]]) 0 12)))

(deftest shell-words-reads-back-every-line-briko-shell-writes
  (let [result (tc/quick-check 300 (prop/for-all [words (gen/not-empty (gen/vector word))]
                                     (= words (commands/shell-words (briko-shell/command-line words))))
                               :seed 4208)]
    (is (:pass? result) (pr-str (:shrunk result)))))

(deftest a-real-shell-splits-the-line-as-shell-words-does
  (if-let [sh (fs/which "sh")]
    (doseq [words [["vtysh" "-c" "show evpn mac vni 4208"] ["echo" "it's" "" "$HOME" "a;b" "`x`" "line\nbreak"]]]
      (let [line (briko-shell/command-line words)
            {:keys [exit out]} (process/run [(str sh) "-c" (str "for w in " (subs line (inc (count (first words)))) "; do printf '%s\\0' \"$w\"; done")])]
        (is (zero? exit))
        (is (= (rest words) (commands/shell-words (subs line (inc (count (first words))))))
            line)
        (is (= (rest words) (butlast (str/split out #"\u0000" -1)))
            "sh reads every word back literally, nothing expanded")))
    (println "SKIPPED a-real-shell-splits-the-line-as-shell-words-does: no sh on the PATH")))

(deftest ssh-remote-takes-an-ssh-argv-apart
  (is (= ["ops@h" ["ceph" "osd" "dump" "--format" "json"]]
         (commands/ssh-remote ["ssh" "-T" "-q" "-o" "BatchMode=yes" "--" "ops@h" "ceph osd dump --format json"])))
  (is (= ["h" []] (commands/ssh-remote ["ssh" "--" "h"])) "ssh without a remote command")
  (is (nil? (commands/ssh-remote ["kubectl" "get" "pods"])))
  (testing "words are the remote words of ssh and the argv of anything else"
    (is (= ["ceph" "status"] (commands/words ["ssh" "--" "h" "ceph status"])))
    (is (= ["kubectl" "get"] (commands/words '("kubectl" "get"))))))
