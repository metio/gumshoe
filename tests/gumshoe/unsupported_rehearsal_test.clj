;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns gumshoe.unsupported-rehearsal-test
  "A --dry-run that reaches a bare interact/confirm! did all a rehearsal can
   do for a book whose change runs outside a plan: it showed the
   confirmation and ran nothing. It says so and exits 0, while a rehearsal
   that reaches a refusal, an unheld precondition or an error keeps
   exiting 1."
  (:require [babashka.fs :as fs]
            [babashka.process :as process]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [gumshoe.flow :as flow]
            [gumshoe.interact :as interact]
            [gumshoe.outcome :as outcome]
            [gumshoe.runbook :as runbook]
            [gumshoe.ui :as ui]))

(def ^:private change-book {:announce? true})

(defn- dry-verdict
  [outcome record]
  (runbook/verdict change-book {:dry-run true} outcome record false))

(deftest a-rehearsal-stopped-at-a-bare-confirmation-exits-0
  (let [{:keys [banner exit]} (dry-verdict :failed {:applied 0 :no-dry-run "restart everything"})]
    (is (= 0 exit))
    (is (= :neutral (:tone banner)))
    (is (str/starts-with? (:text banner) "DRY RUN - this book supports no dry run - nothing was run"))
    (is (not (str/includes? (:text banner) "ABORTED")))))

(deftest a-rehearsal-that-also-failed-elsewhere-keeps-exiting-1
  (doseq [[why outcome record] [["a refusal" :failed {:applied 0 :no-dry-run "x" :refused {:step "s" :messages ["no"]}}]
                                ["an unheld precondition" :failed {:applied 0 :no-dry-run "x" :unmet ["s"]}]
                                ["an unheld precondition, the action ok" :ok {:applied 0 :no-dry-run "x" :unmet ["s"]}]
                                ["a step it could not rehearse" :failed {:applied 0 :no-dry-run "x" :unrehearsed ["s"]}]
                                ["an unexpected error" :error {:applied 0 :no-dry-run "x"}]
                                ["an abort" :failed {:applied 0 :no-dry-run "x" :aborted "declined at the confirmation"}]
                                ["a pause" :failed {:applied 0 :no-dry-run "x" :paused "--from-segment 2"}]
                                ["an incomplete report" :failed {:applied 0 :no-dry-run "x" :incomplete ["nothing was checked"]}]
                                ["a critical finding" :failed {:applied 0 :no-dry-run "x" :findings {:critical 1}}]
                                ["a stopped effect" :failed {:applied 0 :no-dry-run "x" :stopped "kubectl delete"}]]]
    (testing why
      (let [{:keys [banner exit]} (dry-verdict outcome record)]
        (is (= 1 exit) (pr-str banner))
        (is (= :error (:tone banner)) (pr-str banner))
        (is (not (str/includes? (:text banner) "supports no dry run")) (pr-str banner))))))

(deftest a-failed-action-without-the-record-still-fails
  (is (= 1 (:exit (dry-verdict :failed {:applied 0}))))
  (is (false? (outcome/unsupported-rehearsal-only? :failed {:applied 0})))
  (is (false? (outcome/unsupported-rehearsal-only? :error {:no-dry-run "x"})))
  (is (false? (outcome/unsupported-rehearsal-only? :ok {:no-dry-run "x"}))
      "an action that succeeded needs no forgiving")
  (is (true? (outcome/unsupported-rehearsal-only? :failed {:applied 0 :no-dry-run "x"}))))

(deftest the-first-unsupported-confirmation-is-kept
  (binding [outcome/*record* (outcome/fresh)]
    (outcome/unsupported-rehearsal! "first")
    (outcome/unsupported-rehearsal! "second")
    (is (= "first" (:no-dry-run (outcome/current))))))

(deftest outside-a-run-recording-does-nothing
  (is (nil? (outcome/unsupported-rehearsal! "x"))))

(deftest confirm-under-dry-run-records-the-unsupported-rehearsal-and-never-an-abort
  (let [err (java.io.StringWriter.)
        asked (atom false)
        record (outcome/fresh)
        result (binding [flow/*dry-run* true
                         outcome/*record* record
                         *err* err]
                 (with-redefs [ui/backend (fn [kind] (when (= :confirm kind) (fn [& _] (reset! asked true) true)))]
                   (interact/confirm! {:action "restart everything" :target "c" :items ["pod web" "pod db"]})))]
    (is (false? result) "a rehearsal never approves")
    (is (false? @asked) "nobody is asked")
    (is (= "restart everything" (:no-dry-run @record)))
    (is (nil? (:aborted @record)))
    (is (str/includes? (str err) "This will restart everything on 'c':") "the summary is printed")
    (is (str/includes? (str err) "  - pod web"))
    (is (str/includes? (str err) "  - pod db"))
    (is (str/includes? (str err) "this book does not support a dry run - nothing was run"))))

(deftest a-real-run-never-records-an-unsupported-rehearsal
  (let [record (outcome/fresh)]
    (binding [flow/*dry-run* false
              outcome/*record* record
              *err* (java.io.StringWriter.)]
      (with-redefs [ui/backend (fn [kind] (when (= :confirm kind) (constantly false)))]
        (interact/confirm! {:action "restart everything" :target "c" :items ["x"]})))
    (is (nil? (:no-dry-run @record)))
    (is (= "declined at the confirmation" (:aborted @record)))))

;; --- end to end, in a fresh bb ------------------------------------------------------

(defn- absolute-classpath
  []
  (->> (str/split (System/getProperty "java.class.path") #":")
       (map #(str (fs/absolutize %)))
       (str/join ":")))

(defn- run-script
  "Runs [requires body] in a fresh bb from dir, with the command-line
   arguments bound around body."
  [dir [requires body] & args]
  @(process/process {:dir (str dir) :out :string :err :string :continue true
                     :extra-env {"GUMSHOE_ENV" (str (fs/path dir "env.edn")) "NO_COLOR" "1"}}
                    "bb" "-cp" (absolute-classpath) "-e"
                    (str requires "(binding [*command-line-args* " (pr-str (vec args)) "] " body ")")))

(def ^:private bespoke-book
  "A book whose change is gated only by interact/confirm!."
  ["(require '[gumshoe.runbook :as runbook] '[gumshoe.interact :as interact])"
   (str "(runbook/execute! {:description \"restarts\" :announce? false :change? true"
       "                   :action (fn [_ _] (and (interact/confirm! {:action \"restart everything\" :target \"c\" :items [\"pod web\"]})"
       "                                          (do (println (str \"CHANGE\" \" RAN\")) true)))})")])

(def ^:private plan-book-unheld
  "A plan-shaped book whose precondition does not hold."
  ["(require '[gumshoe.runbook :as runbook] '[gumshoe.flow :as flow] '[gumshoe.effect :as effect])"
   (str "(runbook/execute! {:description \"labels\" :announce? false :change? true"
       "                   :action (fn [_ _] (flow/change! {:confirmation {:action \"label\" :target \"c\" :items [\"x\"]}"
       "                                                    :precondition (constantly false)"
       "                                                    :effect [(effect/kubectl \"c\" \"label\" \"x\" \"a=b\")]}))})")])

(def ^:private bespoke-book-throwing
  "A book that throws before it reaches its bare confirmation."
  ["(require '[gumshoe.runbook :as runbook])"
   "(runbook/execute! {:description \"restarts\" :announce? false :change? true :action (fn [_ _] (throw (ex-info \"boom\" {})))})"])

(deftest a-dry-run-of-a-book-gated-only-by-confirm-exits-0
  (fs/with-temp-dir [dir {}]
    (let [{:keys [exit out err]} (run-script dir bespoke-book "--dry-run")
          output (str out err)]
      (is (= 0 exit) output)
      (is (str/includes? output "This will restart everything on 'c':") "the summary is printed")
      (is (str/includes? output "  - pod web"))
      (is (str/includes? output "DRY RUN - this book supports no dry run - nothing was run") output)
      (is (not (str/includes? output "ABORTED")) output)
      (is (not (str/includes? output "CHANGE RAN")) "nothing ran"))))

(deftest a-dry-run-whose-precondition-does-not-hold-exits-1
  (fs/with-temp-dir [dir {}]
    (let [{:keys [exit out err]} (run-script dir plan-book-unheld "--dry-run")
          output (str out err)]
      (is (= 1 exit) output)
      (is (str/includes? output "would run: kubectl label x a=b") output)
      (is (str/includes? output "the precondition of label does not hold") output)
      (is (not (str/includes? output "supports no dry run")) output))))

(deftest a-dry-run-that-throws-exits-1
  (fs/with-temp-dir [dir {}]
    (let [{:keys [exit out err]} (run-script dir bespoke-book-throwing "--dry-run")
          output (str out err)]
      (is (= 1 exit) output)
      (is (str/includes? output "unexpected error") output)
      (is (not (str/includes? output "supports no dry run")) output))))
