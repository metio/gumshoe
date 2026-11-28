;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns gumshoe.commands-test
  (:require [briko.process.fake :as fake]
            [clojure.test :refer [deftest is testing]]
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
