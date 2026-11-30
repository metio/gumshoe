;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns gumshoe.hooks-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [gumshoe.hooks :as hooks]))

;; The registry is a process-wide atom; reset it around each test so one test's
;; hooks never fire in another.
(use-fixtures :each (fn [t]
                      (reset! @#'hooks/post-hooks [])
                      (reset! @#'hooks/pre-hooks [])
                      (t)
                      (reset! @#'hooks/post-hooks [])
                      (reset! @#'hooks/pre-hooks [])))

(deftest runs-registered-hooks-with-context-test
  (testing "every registered hook is called with the run context"
    (let [seen (atom [])]
      (hooks/register-post-hook! (fn [ctx] (swap! seen conj (:outcome ctx))))
      (hooks/register-post-hook! (fn [ctx] (swap! seen conj (:description ctx))))
      (hooks/run-post-hooks! {:outcome :ok :description "drain a node"})
      (is (= [:ok "drain a node"] @seen)))))

(deftest a-throwing-hook-is-warned-not-fatal-test
  (testing "a hook that throws is warned about and the others still run"
    (let [ran (atom false)
          err (java.io.StringWriter.)]
      (hooks/register-post-hook! (fn [_] (throw (ex-info "boom" {}))))
      (hooks/register-post-hook! (fn [_] (reset! ran true)))
      (binding [*err* err]
        (hooks/run-post-hooks! {:outcome :failed}))
      (is (true? @ran) "a later hook still runs after an earlier one throws")
      (is (str/includes? (str err) "post-hook failed")))))

(deftest no-hooks-is-a-no-op-test
  (testing "with nothing registered, running hooks does nothing and never throws"
    (is (nil? (hooks/run-post-hooks! {:outcome :ok})))
    (is (zero? (hooks/registered-count)))))

(deftest pre-hooks-allow-by-default-test
  (testing "with no pre-hooks, or all allowing, the run is allowed"
    (is (:allowed? (hooks/run-pre-hooks! {:change? true})))
    (hooks/register-pre-hook! (constantly true))
    (is (:allowed? (hooks/run-pre-hooks! {:change? true})))))

(deftest a-pre-hook-can-veto-with-a-reason-test
  (testing "returning {:allow? false :reason} blocks the run and surfaces the reason"
    (hooks/register-pre-hook! (fn [{:keys [change?]}]
                                (if change? {:allow? false :reason "change freeze"} true)))
    (let [blocked (hooks/run-pre-hooks! {:change? true})
          allowed (hooks/run-pre-hooks! {:change? false})]
      (is (false? (:allowed? blocked)))
      (is (= "change freeze" (:reason blocked)))
      (is (:allowed? allowed) "a read-only run is not blocked by this gate")))
  (testing "a bare false also vetoes, with a default reason"
    (reset! @#'hooks/pre-hooks [])
    (hooks/register-pre-hook! (constantly false))
    (is (false? (:allowed? (hooks/run-pre-hooks! {}))))))

(deftest a-throwing-pre-hook-fails-open-test
  (testing "a broken gate warns and allows, so it can never block emergency response"
    (let [err (java.io.StringWriter.)]
      (hooks/register-pre-hook! (fn [_] (throw (ex-info "boom" {}))))
      (binding [*err* err]
        (is (:allowed? (hooks/run-pre-hooks! {:change? true}))))
      (is (clojure.string/includes? (str err) "pre-hook failed")))))

(deftest an-assert-throwing-hook-does-not-escape-test
  (testing "a hook that trips an assert throws an Error, not an Exception, and must still be contained"
    (let [err (java.io.StringWriter.)]
      (hooks/register-pre-hook! (fn [_] (assert false "gate bug")))
      (binding [*err* err]
        (is (:allowed? (hooks/run-pre-hooks! {:change? true})) "pre-hooks still fail open")))
    (let [ran (atom false)
          err (java.io.StringWriter.)]
      (hooks/register-post-hook! (fn [_] (assert false "post bug")))
      (hooks/register-post-hook! (fn [_] (reset! ran true)))
      (binding [*err* err]
        (hooks/run-post-hooks! {:outcome :ok}))
      (is (true? @ran) "a later post-hook still runs after an Error in an earlier one"))))

(defn- alive?
  "Whether the process pid still runs."
  [pid]
  (boolean (some-> (java.lang.ProcessHandle/of pid) (.orElse nil) .isAlive)))

(defn- gone-within?
  "Whether the process pid has ended within ms milliseconds."
  [pid ms]
  (let [deadline (+ (System/currentTimeMillis) ms)]
    (loop []
      (cond
        (not (alive? pid)) true
        (< deadline (System/currentTimeMillis)) false
        :else (do (Thread/sleep 20) (recur))))))

(defn- sleeper
  "Starts `sh -c 'sleep 300 & wait'`, a shell holding a child of its own,
   and returns the shell's process."
  ^Process []
  (.start (ProcessBuilder. ^java.util.List (vec ["sh" "-c" "sleep 300 & wait"]))))

(defn- grandchildren
  "The pids of the descendants of proc."
  [^Process proc]
  (mapv #(.pid ^java.lang.ProcessHandle %) (iterator-seq (.iterator (.descendants proc)))))

(deftest a-timed-out-pre-hook-is-interrupted-test
  (testing "the hook's thread is interrupted at the timeout instead of left running"
    (let [interrupted (promise)]
      (hooks/register-pre-hook! {:hook (fn [_]
                                         (try (Thread/sleep 5000) true
                                              (catch InterruptedException _ (deliver interrupted true) true)))
                                 :timeout-ms 50})
      (binding [*err* (java.io.StringWriter.)]
        (is (true? (:allowed? (hooks/run-pre-hooks! {} {:declared nil :unreadable nil}))) "fail-open still allows"))
      (is (true? (deref interrupted 2000 false)) "the hung hook was interrupted"))))

(deftest a-timed-out-post-hook-is-interrupted-test
  (with-redefs [hooks/hook-timeout-ms 50]
    (let [interrupted (promise)
          err (java.io.StringWriter.)]
      (hooks/register-post-hook! (fn [_]
                                   (try (Thread/sleep 5000)
                                        (catch InterruptedException _ (deliver interrupted true)))))
      (binding [*err* err]
        (hooks/run-post-hooks! {:outcome :ok}))
      (is (true? (deref interrupted 2000 false)) "the hung hook was interrupted")
      (is (str/includes? (str err) "post-hook timed out - stopped")))))

(deftest a-timed-out-hook-has-its-processes-killed-test
  (doseq [[label run!] [["pre-hook" (fn [hook]
                                      (hooks/register-pre-hook! {:hook hook :timeout-ms 300})
                                      (hooks/run-pre-hooks! {} {:declared nil :unreadable nil}))]
                        ["post-hook" (fn [hook]
                                       (with-redefs [hooks/hook-timeout-ms 300]
                                         (hooks/register-post-hook! hook)
                                         (hooks/run-post-hooks! {:outcome :ok})))]]]
    (reset! @#'hooks/post-hooks [])
    (reset! @#'hooks/pre-hooks [])
    (let [started (promise)
          ;; a hook that starts a program, ignores interruption and waits forever
          hook (fn [_]
                 (let [p (sleeper)]
                   (Thread/sleep 100)
                   (deliver started {:shell (.pid p) :children (grandchildren p)})
                   (loop [] (try (.waitFor p) (catch InterruptedException _ nil)) (when (.isAlive p) (recur)))
                   true))]
      (binding [*err* (java.io.StringWriter.)]
        (run! hook))
      (let [{:keys [shell children]} (deref started 2000 nil)]
        (is (some? shell) label)
        (is (seq children) (str label ": the shell started its sleep"))
        (is (gone-within? shell 2000) (str label ": the hook's program was killed"))
        (doseq [pid children]
          (is (gone-within? pid 2000) (str label ": its child was killed too")))))))

(deftest processes-that-existed-before-the-hook-survive-test
  (let [book-child (sleeper)]
    (try
      (hooks/register-pre-hook! {:hook (fn [_] (Thread/sleep 5000) true) :timeout-ms 50})
      (binding [*err* (java.io.StringWriter.)]
        (hooks/run-pre-hooks! {} {:declared nil :unreadable nil}))
      (Thread/sleep 100)
      (is (.isAlive book-child) "a process the book held before the hook ran is left alone")
      (finally
        (let [all (cons (.toHandle book-child) (vec (iterator-seq (.iterator (.descendants book-child)))))]
          (run! #(.destroyForcibly ^java.lang.ProcessHandle %) all))))))

(deftest an-interrupted-caller-stops-the-hook-test
  (let [interrupted (promise)
        caller (Thread. ^Runnable
                (fn []
                  (try
                    (hooks/run-pre-hooks! {} {:declared nil :unreadable nil})
                    (catch InterruptedException _ nil))))]
    (hooks/register-pre-hook! {:hook (fn [_]
                                       (try (Thread/sleep 10000) true
                                            (catch InterruptedException _ (deliver interrupted true) true)))
                               :timeout-ms 20000})
    (.start caller)
    (Thread/sleep 200)
    (.interrupt caller)
    (.join caller 2000)
    (is (not (.isAlive caller)) "the caller returned")
    (is (true? (deref interrupted 2000 false)) "the hook was interrupted with it")))
