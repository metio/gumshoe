;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns gumshoe.fuzzy-finder-test
  (:require [babashka.fs :as fs]
            [briko.finder :as finder]
            [briko.finder.fake :as finder-fake]
            [briko.process.fake :as process-fake]
            [briko.terminal.fake :as terminal-fake]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [gumshoe.fuzzy-finder :as fuzzy]
            [gumshoe.offline :as offline]
            [gumshoe.shell :as shell]
            [gumshoe.stdout :as stdout]))

(deftest pick-options-test
  (testing "a seed query is passed on"
    (is (= "worker-1" (:query (fuzzy/pick-options "Node" {:query "worker-1" :auto-select? false})))))
  (testing "no auto-accept when :auto-select? is false - the operator must confirm a seeded match"
    (is (false? (:auto-select? (fuzzy/pick-options "Node" {:query "worker-1" :auto-select? false})))))
  (testing "auto-accept by default - a launcher may run a unique match"
    (is (true? (:auto-select? (fuzzy/pick-options "Which book?" {:query "scale up"})))))
  (testing "a blank query or preview is left out"
    (is (not (contains? (fuzzy/pick-options "Node" {:query "" :preview ""}) :query)))
    (is (not (contains? (fuzzy/pick-options "Node" {:query "" :preview ""}) :preview))))
  (testing "the console decides attendance where the streams cannot be told"
    (is (= :console (:when-unknown (fuzzy/pick-options "Node" {}))))))

(def ^:private pick-with #'fuzzy/pick-with)

(def ^:private attended
  (terminal-fake/terminal {:tty {:stdin true :stderr true}}))

(defn- fake-fzf
  "A shell script standing in for fzf, so a pick runs against a real process."
  [body]
  (let [file (java.io.File/createTempFile "fake-fzf" ".sh")]
    (spit file (str "#!/bin/sh\n" body "\n"))
    (.setExecutable file true)
    (.deleteOnExit file)
    (str file)))

(defn- pick-one-through
  "Picks one of candidates through the fzf stand-in running body."
  [body candidates]
  (pick-with finder/pick-one (finder/program (fake-fzf body) :fzf) "Pod" candidates
             (assoc (fuzzy/pick-options "Pod" {}) :terminal attended)))

(def ^:private many-candidates
  (mapv #(str "namespace-" (mod % 97) "/pod-" %) (range 100000)))

(deftest an-early-exit-selects-nothing
  (testing "fzf leaving before it read every candidate (ESC) is no selection"
    (is (nil? (pick-one-through "exit 130" many-candidates))))
  (testing "a pick made before every candidate was read still comes back"
    (is (= "namespace-1/pod-1" (pick-one-through "head -n 2 | tail -n 1" many-candidates))))
  (testing "a pick after reading everything comes back"
    (is (= "namespace-89/pod-99999" (pick-one-through "tail -n 1" many-candidates)))))

(deftest a-candidate-cannot-answer-as-another
  (testing "a name holding a line break is one row, and the pick maps back by position"
    (is (= "a\nb" (pick-one-through "tail -n 1" ["b" "a\nb"])))))

(deftest a-pick-with-nobody-at-a-terminal-selects-nothing-and-warns
  (let [err (java.io.StringWriter.)
        f (finder-fake/finder [:first])]
    (binding [*err* err *out* err]
      (stdout/with-terminal (terminal-fake/terminal {:tty {:stdin false :stderr false}})
        (is (nil? (fuzzy/select-single "Node" ["a" "b"])))
        (is (nil? (pick-with finder/pick-one f "Node" ["a" "b"] (fuzzy/pick-options "Node" {}))))))
    (is (str/includes? (str err) "no terminal to choose Node"))
    (is (empty? (finder-fake/calls f)) "no picker is drawn")))

(deftest the-fake-finder-answers-through-pick-with
  (let [f (finder-fake/finder [[1]])]
    (is (= "b" (pick-with finder/pick-one f "Node" ["a" "b"]
                          (assoc (fuzzy/pick-options "Node" {:query "b"}) :terminal attended))))
    (is (= "b" (:query (:opts (first (finder-fake/calls f))))))))

(deftest the-picker-runs-with-every-child's-environment
  (testing "fzf, whose preview may run kubectl, gets KUBERC=off like every other child"
    (let [runner (process-fake/runner [[(constantly true) {:exit 0 :out "0\ta\n"}]])]
      (shell/with-runner runner
        (is (= "a" (pick-with finder/pick-one (finder/program "fzf" :fzf {:runner (shell/child-runner)})
                              "Node" ["a" "b"] (assoc (fuzzy/pick-options "Node" {}) :terminal attended)))))
      (is (= "off" (get-in (first (process-fake/calls runner)) [:opts :extra-env "KUBERC"]))))))

(deftest the-picker-is-refused-offline
  (is (thrown? Exception
               (offline/forbidding
                "a test that reads nothing"
                #(pick-with finder/pick-one (finder/program "fzf" :fzf {:runner (shell/child-runner)})
                           "Node" ["a" "b"] (assoc (fuzzy/pick-options "Node" {}) :terminal attended))))))

(deftest an-unattended-pick-takes-only-the-lone-match-fzf-filters
  (if (fs/which "fzf")
    (let [err (java.io.StringWriter.)]
      (binding [*err* err *out* err]
        (stdout/with-terminal (terminal-fake/terminal {:tty {:stdin false :stderr false}})
          (is (= "scale-up" (fuzzy/select-single "Book" ["drain" "scale-up" "cordon"] "scale")))
          (is (nil? (fuzzy/select-single "Book" ["scale-up" "scale-down"] "scale")) "two matches choose nothing")
          (is (nil? (fuzzy/select-single "Book" ["scale-up"] {:query "scale" :auto-select? false}))
              "a pick that must be confirmed is never taken unattended")
          (is (nil? (fuzzy/select-single "Book" ["scale-up"])) "without a query nothing is taken")))
      (is (str/includes? (str err) "no terminal to choose Book")))
    (do (println "SKIPPED an-unattended-pick-takes-only-the-lone-match-fzf-filters - needs fzf on the PATH")
        (is (nil? (fs/which "fzf"))))))

(deftest backend-options-normalises-the-pick-options
  (is (= {:query nil :auto-select? true :preview nil} (fuzzy/backend-options {})))
  (is (= {:query nil :auto-select? false :preview nil}
         (fuzzy/backend-options {:query "" :auto-select? false :preview ""})))
  (is (= {:query "w" :auto-select? true :preview "kubectl describe node {}"}
         (fuzzy/backend-options {:query "w" :auto-select? :yes :preview "kubectl describe node {}"}))))

(deftest select-route-sends-a-pick-that-must-not-auto-select-past-an-undeclared-backend
  (doseq [[facts route] [[{:backend? false :select-options? true :auto-select? false} :built-in]
                         [{:backend? false :select-options? nil :auto-select? true} :built-in]
                         [{:backend? true :select-options? true :auto-select? false} :backend-options]
                         [{:backend? true :select-options? true :auto-select? true} :backend-options]
                         [{:backend? true :select-options? nil :auto-select? true} :backend-query]
                         [{:backend? true :select-options? nil :auto-select? nil} :backend-query]
                         [{:backend? true :select-options? nil :auto-select? false} :built-in]]]
    (is (= route (fuzzy/select-route facts)) (pr-str facts))))
