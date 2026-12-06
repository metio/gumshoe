;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns gumshoe.reproducer-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [gumshoe.clipboard :as clipboard]
            [gumshoe.config :as config]
            [gumshoe.reproducer :as reproducer]
            [gumshoe.shell :as shell]))

(deftest script-content-test
  (let [script (reproducer/script-content "detectives/nodes"
                                          ["kubectl get nodes -o json"
                                           "kubectl get pods -o json"])]
    (testing "the script is a runnable shell file naming its source and commands"
      (is (str/starts-with? script "#!/usr/bin/env sh"))
      (is (str/includes? script "detectives/nodes"))
      (is (str/includes? script "kubectl get nodes -o json"))
      (is (str/includes? script "kubectl get pods -o json")))))

(deftest recording-captures-commands-test
  (testing "commands run through the shell layer are recorded verbatim"
    (let [before (count (shell/recording))]
      (shell/stdout-of "true" "recording-probe")
      (let [after (shell/recording)]
        (is (= (inc before) (count after)))
        (is (= "true recording-probe" (last after)))))))

(deftest a-recorded-command-replays-with-the-same-arguments
  (shell/execute "printf" "%s|" "a b;c" "{range .items[*]}{\"\\t\"}" "it's")
  (let [line (last (shell/recording))
        replay (shell/execute "sh" "-c" line)]
    (is (= "printf '%s|' 'a b;c' '{range .items[*]}{\"\\t\"}' 'it'\\''s'" line))
    (is (= "a b;c|{range .items[*]}{\"\\t\"}|it's|" (:out replay)))))

(deftest only-an-explicit-true-sends-a-reproducer-to-the-clipboard
  (testing "an absent setting keeps the script off the clipboard"
    (is (false? (reproducer/clipboard? nil))))
  (testing "true opts in"
    (is (true? (reproducer/clipboard? true))))
  (testing "false, and any value that is not exactly true, keep it off"
    (doseq [setting [false "true" :true 1 {:clipboard true} [true]]]
      (is (false? (reproducer/clipboard? setting)) (pr-str setting)))))

(deftest the-setting-is-read-from-the-top-level-reproducer-map
  (is (= [:reproducer :clipboard] reproducer/clipboard-setting)))

(defn- offer-with
  "Runs offer! with env.edn's reproducer setting stubbed to setting and a
   clipboard tool that records what it was handed, returning
   {:stderr .. :copied [..] :path ..}."
  [setting]
  (let [copied (atom [])
        err (java.io.StringWriter.)]
    (with-redefs [shell/recording (constantly ["kubectl get nodes -o json"])
                  config/value (fn ([path] (when (= path reproducer/clipboard-setting) setting))
                                 ([path default] (if (= path reproducer/clipboard-setting) setting default)))
                  clipboard/copy! (fn [content] (swap! copied conj content) "wl-copy")]
      (binding [*err* err]
        (reproducer/offer! "detectives/nodes")))
    (let [stderr (str err)
          path (second (re-find #"saved to (\S+)" stderr))]
      {:stderr stderr :copied @copied :path path})))

(deftest offer-prints-the-path-and-copies-only-when-opted-in
  (doseq [[setting copies?] [[nil false] [false false] ["yes" false] [true true]]]
    (testing (str "setting " (pr-str setting))
      (let [{:keys [stderr copied path]} (offer-with setting)]
        (try
          (is (some? path) stderr)
          (is (str/includes? stderr (str "sh " path)) stderr)
          (if copies?
            (do (is (= [(slurp path)] copied))
                (is (str/includes? stderr "on your clipboard (wl-copy)")))
            (do (is (empty? copied))
                (is (not (str/includes? stderr "clipboard")))))
          (finally
            (when path (.delete (java.io.File. ^String path)))))))))
