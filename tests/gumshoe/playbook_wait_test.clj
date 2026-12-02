;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns gumshoe.playbook-wait-test
  "A wait step polls post-checks until the state they name holds, for state
   something other than the operator brings about. It asks nothing,
   announces nothing and changes nothing, fails closed, ends the judgement
   before the confirmation as a waiting pause does, and a rehearsal polls
   nothing. The world here is an atom: the steps' effects change it, and a
   wait's check plays the controller that changes it while the run waits."
  (:require [briko.text :as text]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [gumshoe.effect :as effect]
            [gumshoe.flow :as flow]
            [gumshoe.interact :as interact]
            [gumshoe.kubectl :as kubectl]
            [gumshoe.mutation :as mutation]
            [gumshoe.outcome :as outcome]
            [gumshoe.playbook :as playbook]
            [gumshoe.reads.result :as result]
            [gumshoe.shell :as shell]
            [gumshoe.testing.commands :as commands]
            [gumshoe.verify :as verify]))

;; --- steps ---------------------------------------------------------------------------

(defn- change
  "A change step named action whose effect applies (apply-to world) and
   whose refusal is (refuse world), recording each refusal call with the
   phase it ran in under :judged."
  [action world refuse apply-to]
  {:select {:mode :one :label "Release"}
   :confirm {:action action}
   :refusal (fn [_]
              (swap! world update :judged (fnil conj []) [action mutation/*phase*])
              (refuse @world))
   :effect (fn [_] (effect/plan (effect/note action)))
   ::apply apply-to})

(defn- commit
  "A change that commits the release, which a controller installs later."
  [world]
  (change "commit" world (constantly nil) #(assoc % :committed? true)))

(defn- purge
  "A change that refuses until the release is installed, and purges the
   leftovers when applied."
  [world]
  (change "purge" world #(when-not (:installed? %) "the release is not installed yet") #(assoc % :purged? true)))

(defn- installed
  "A post-check that the release is installed. Each attempt counts under
   :polled; the controller installs a committed release on the attempt
   `after`, so the wait sees it only by polling."
  [world after]
  {:description "the release is installed"
   :timeout 60 :interval 5
   :check (fn []
            (let [{:keys [polled committed?]} (swap! world update :polled (fnil inc 0))]
              (when (and committed? (>= polled after))
                (swap! world assoc :installed? true))
              (true? (:installed? @world))))})

(defn- wait-for
  "A wait step titled title whose post-checks are (checks-of world)."
  [title checks-of]
  {:title title :wait (fn [_] (checks-of))})

(defn- run
  "Runs a playbook of steps against moodle with the world starting as
   world, on a clock that advances without sleeping. A pause would fail the
   test, since no step here needs a person. Returns the result, what was
   printed, the confirmations asked, the effects applied
   in order, the outcome record and the world after."
  [world steps & {:keys [dry-run? attended?] :or {attended? false}}]
  (let [asked (atom [])
        applied (atom [])
        clock (atom 0)
        by-action (into {} (keep (fn [s] (when-let [f (::apply s)] [(get-in s [:confirm :action]) f])) steps))
        record (outcome/fresh)
        out (java.io.StringWriter.)
        result (with-redefs-fn
                 {#'gumshoe.playbook/attended? (constantly attended?)
                  #'gumshoe.playbook/wait-for-operator! (fn [what] (throw (ex-info (str "asked the operator: " what) {})))}
                 #(with-redefs [kubectl/current-context (constantly "ctx")
                                kubectl/current-cluster (constantly "cluster")
                                interact/confirm! (fn [{:keys [action]}] (swap! asked conj action) true)
                                effect/run! (fn [plan]
                                              (doseq [[_ action] plan]
                                                (swap! applied conj action)
                                                (swap! world (by-action action)))
                                              true)]
                    (binding [*out* out *err* out
                              outcome/*record* record
                              flow/*dry-run* (boolean dry-run?)
                              shell/*runner* (commands/answering
                                              (fn [& argv]
                                                (swap! world update :commands (fnil conj []) (vec argv))
                                                {:exit 1 :out "" :err "no command runs in this test"}))
                              verify/*clock* {:now (fn [] @clock) :sleep (fn [ms] (swap! clock + (long ms)))}]
                      (playbook/run-on! {:select {:mode :one :label "Release"}
                                         :confirm {:action "adopt the release"}
                                         :steps (mapv (fn [s] (dissoc s ::apply)) steps)}
                                        "moodle" {} nil))))]
    {:result result :out (text/strip-escapes (str out)) :asked @asked
     :applied @applied :record @record :world @world}))

;; --- what a wait step is -------------------------------------------------------------

(deftest a-step-declaring-only-wait-is-a-wait
  (is (= :wait (playbook/kind {:wait (fn [_] [])})))
  (is (= :wait (playbook/kind {:title "t" :wait (fn [_] []) :prerequisites {} :options {} :recovery "r"}))))

(deftest a-wait-step-that-declares-another-kind-is-refused
  (doseq [extra [{:effect (fn [_] [])} {:check (constantly true)} {:pause "act"} {:verify (fn [_] [])}]]
    (testing (pr-str (keys extra))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"only waits"
                            (playbook/kind (merge {:wait (fn [_] [])} extra)))))))

(deftest a-wait-that-is-not-a-function-is-refused
  (doseq [wait [[{:description "d" :check (constantly true)}] {:description "d"} nil "the release"]]
    (testing (pr-str wait)
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"function of the step's context"
                            (playbook/kind {:wait wait}))))))

(deftest a-wait-is-numbered-and-listed-in-the-confirmation-and-help
  (let [w (atom {})
        steps [(commit w) (wait-for "Flux installs the release" #(vector (installed w 1))) (purge w)]
        numbered (playbook/numbered steps)
        pb {:select {:mode :one :label "Release"} :confirm {:action "adopt"} :steps steps}]
    (is (= ["1/3 commit" "2/3 Flux installs the release" "3/3 purge"] (mapv ::playbook/title numbered)))
    (is (= [1 1 1] (mapv ::playbook/segment numbered)) "a wait does not open a segment")
    (is (= ["moodle" "1/3 commit" "2/3 Flux installs the release" "3/3 purge"]
           (vec (:items (playbook/confirmation pb numbered {:target "moodle"})))))
    (is (some #{"  2/3 Flux installs the release - waits until its checks hold, asking nothing"}
              (playbook/details pb)))
    (is (not (contains? (playbook/all-options pb) :from-segment)))))

;; --- which steps are judged before the confirmation ----------------------------------

(deftest prejudgeable-stops-at-a-wait-wherever-it-stands
  (let [w (atom {})
        c (commit w) k {:title "look" :check (constantly true)} wt (wait-for "wait" (constantly []))]
    (doseq [[label steps waits-first? =>]
            [["a change after a wait" [wt c] true nil]
             ["a change after a wait opening a resumed segment" [wt c] false nil]
             ["a change after checks and a wait" [k wt c] false nil]
             ["a change before a wait" [c wt c] true [0]]
             ["a wait alone" [wt] true nil]]]
      (testing label
        (is (= => (playbook/prejudgeable steps waits-first?)))))))

;; --- a whole run ---------------------------------------------------------------------

(deftest a-wait-polls-until-the-state-holds-asking-nothing-and-changing-nothing
  (let [world (atom {})
        {:keys [result asked applied record out] :as run}
        (run world [(commit world) (wait-for "Flux installs the release" #(vector (installed world 3))) (purge world)])]
    (is (true? result) out)
    (is (= ["adopt the release"] asked) "the playbook's one confirmation, and no other")
    (is (= ["commit" "purge"] applied) "the wait applied nothing")
    (is (= 3 (:polled (:world run))) "it polled until the controller installed the release")
    (is (true? (:verified record)))
    (is (= [["commit" :derive] ["commit" :judge] ["purge" :judge]] (:judged (:world run)))
        "the change after the wait is judged when reached, never before the confirmation")))

(deftest a-wait-needs-no-terminal
  (doseq [attended? [false true]]
    (testing (str "attended? " attended?)
      (let [world (atom {})
            {:keys [result applied]} (run world [(commit world) (wait-for "w" #(vector (installed world 1))) (purge world)]
                                          :attended? attended?)]
        (is (true? result))
        (is (= ["commit" "purge"] applied))))))

(deftest a-change-after-a-wait-is-not-refused-before-the-confirmation
  (testing "the purge refuses until the release is installed, which only the wait brings about"
    (let [world (atom {})
          {:keys [result asked applied]}
          (run world [(commit world) (wait-for "w" #(vector (installed world 1))) (purge world)])]
      (is (true? result))
      (is (= ["adopt the release"] asked))
      (is (= ["commit" "purge"] applied))))
  (testing "a wait first in the playbook keeps the change after it from being judged up front"
    (let [world (atom {:committed? true})
          {:keys [result asked applied]} (run world [(wait-for "w" #(vector (installed world 2))) (purge world)])]
      (is (true? result))
      (is (= ["adopt the release"] asked))
      (is (= ["purge"] applied))))
  (testing "control: a check in its place leaves the purge judged before the confirmation, and refused"
    (let [world (atom {:committed? true})
          {:keys [result asked applied out]}
          (run world [{:title "look" :check (constantly true)} (purge world)])]
      (is (false? result))
      (is (= [] asked))
      (is (= [] applied))
      (is (str/includes? out "refusing: the release is not installed yet") out))))

(deftest a-wait-that-never-holds-stops-the-playbook
  (let [world (atom {})
        {:keys [result applied record out]}
        (run world [(commit world) (wait-for "w" #(vector (installed world 1000))) (purge world)])]
    (is (false? result))
    (is (= ["commit"] applied) "the change after the wait never ran")
    (is (str/includes? out "NOT verified within 60s: the release is installed") out)
    (is (= ["the release is installed"] (:unverified record)))
    (is (= 13 (:polled @world)) "it polled every interval of its window, then gave up")))

(deftest a-wait-fails-closed-when-a-read-does-not-answer
  (testing "a check whose read never answers is not verified, so the window ends in a failure"
    (let [world (atom {})
          unread {:description "the release is installed" :timeout 30 :interval 10
                  :check (fn [] (swap! world update :polled (fnil inc 0))
                           (throw (result/unread-exception "the API server did not answer")))}
          {:keys [result applied out]} (run world [(commit world) (wait-for "w" #(vector unread)) (purge world)])]
      (is (false? result))
      (is (= ["commit"] applied))
      (is (str/includes? out "the last read did not answer: the API server did not answer") out)
      (is (< 1 (:polled @world)) "it kept polling for an answer")))
  (testing "a check whose read answered nothing is read under strict reads, so nil does not hold"
    (let [world (atom {})
          strict (atom [])
          nil-read {:description "the release is installed" :timeout 0 :interval 1
                    :check (fn [] (swap! strict conj kubectl/*strict-reads*) (verify/object-holds? nil (constantly true)))}
          {:keys [result applied]} (run world [(commit world) (wait-for "w" #(vector nil-read)) (purge world)])]
      (is (false? result))
      (is (= ["commit"] applied))
      (is (every? true? @strict)))))

(deftest a-wait-that-cannot-prove-its-state-fails-the-step
  (doseq [[label checks-of words]
          [["no post-check" (constantly []) "declares no post-check"]
           ["nil" (constantly nil) "declares no post-check"]
           ["a soft post-check" #(vector {:description "d" :soft? true :check (constantly false)}) ":soft?"]
           ["something other than post-check maps" (constantly ["the release"]) "not a map"]
           ["a malformed post-check" #(vector {:check (constantly true)}) "malformed post-check"]
           ["a :wait that throws" #(throw (ex-info "no target" {})) "could not name its post-checks - no target"]
           ["a :wait that reads" #(do (shell/execute "kubectl" "get" "pods") [{:description "d" :check (constantly true)}])
            "could not name its post-checks"]]]
    (testing label
      (let [world (atom {})
            {:keys [result applied out]} (run world [(commit world) (wait-for "w" checks-of) (purge world)])]
        (is (false? result) out)
        (is (= ["commit"] applied) "nothing after the wait ran")
        (is (str/includes? out words) out)
        (is (nil? (:commands @world)) "no command ran")))))

(deftest a-wait-takes-one-post-check-or-several
  (let [world (atom {})
        {:keys [result out]} (run world [(commit world)
                                        {:title "w" :wait (fn [_] (installed world 1))}
                                        (purge world)])]
    (is (true? result) out))
  (let [world (atom {})
        other {:description "the pods are ready" :check (constantly true)}
        {:keys [result out]} (run world [(commit world)
                                        {:title "w" :wait (fn [_] (list (installed world 1) other))}
                                        (purge world)])]
    (is (true? result) out)
    (is (str/includes? out "the pods are ready") out))
  (testing "every check must hold"
    (let [world (atom {})
          never {:description "the pods are ready" :timeout 0 :check (constantly false)}
          {:keys [result applied]} (run world [(commit world)
                                               {:title "w" :wait (fn [_] [(installed world 1) never])}
                                               (purge world)])]
      (is (false? result))
      (is (= ["commit"] applied)))))

(deftest a-wait-sees-the-steps-context
  (let [world (atom {})
        seen (atom nil)
        {:keys [result]} (run world [{:title "w" :wait (fn [ctx] (reset! seen ctx)
                                                        [{:description "d" :check (constantly true)}])}
                                     (commit world)])]
    (is (true? result))
    (is (= "moodle" (:target @seen)))
    (is (= "ctx" (:context @seen)))))

;; --- a rehearsal ---------------------------------------------------------------------

(deftest a-rehearsal-says-what-it-would-wait-for-and-polls-nothing
  (let [world (atom {})
        {:keys [result asked applied out]}
        (run world [(commit world) (wait-for "Flux installs the release" #(vector (installed world 1))) (purge world)]
             :dry-run? true)]
    (is (true? result) out)
    (is (= [] asked))
    (is (= [] applied))
    (is (nil? (:polled @world)) "no check ran")
    (is (str/includes? out "would wait: Flux installs the release") out)
    (is (str/includes? out "until the release is installed (up to 60s)") out)))

(deftest a-rehearsal-of-a-wait-whose-checks-read-to-be-named-still-polls-nothing
  (let [world (atom {})
        {:keys [result out]} (run world [(wait-for "w" #(do (shell/execute "kubectl" "get" "pods")
                                                           [{:description "d" :check (constantly true)}]))
                                         (commit world)]
                                  :dry-run? true)]
    (is (true? result) out)
    (is (str/includes? out "would wait: w") out)
    (is (not (str/includes? out "until d")) out)
    (is (nil? (:commands @world)) "no command ran")))

(deftest a-rehearsal-judges-no-change-after-a-wait-done
  (let [world (atom {})
        done-purge (assoc (purge world) :done (fn [_] true))
        {:keys [out]} (run world [(wait-for "w" #(vector (installed world 1))) done-purge] :dry-run? true)]
    (is (not (str/includes? out "skipped, already done")) out)))

(deftest a-wait-over-a-set-that-stays-empty-fails
  (let [world (atom {})
        empty-set {:description "every route is Accepted" :timeout 10 :interval 5 :over [] :each some?}
        {:keys [result applied record out]} (run world [(commit world) (wait-for "w" #(vector empty-set)) (purge world)])]
    (is (false? result) out)
    (is (= ["commit"] applied) "nothing after the wait ran")
    (is (nil? (:unconfirmed record)) "a wait does not go on over nothing to verify")
    (is (str/includes? out "NOT verified within 10s: every route is Accepted - the set it checks is empty") out))
  (testing "control: members that hold let the run go on"
    (let [world (atom {:installed? true})
          held {:description "every route is Accepted" :over [1] :each some?}
          {:keys [result applied]} (run world [(commit world) (wait-for "w" #(vector held)) (purge world)])]
      (is (true? result))
      (is (= ["commit" "purge"] applied)))))
