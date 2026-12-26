;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns gumshoe.interact-test
  (:require [briko.prompt.fake :as prompt-fake]
            [briko.terminal.fake :as fake]
            [briko.text :as text]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [gumshoe.command :as command]
            [gumshoe.config :as config]
            [gumshoe.console :as console]
            [gumshoe.fuzzy-finder :as fuzzy]
            [gumshoe.interact :as interact]
            [gumshoe.outcome :as outcome]
            [gumshoe.shell :as shell]
            [gumshoe.testing.commands :as commands]
            [gumshoe.stdout :as stdout]
            [gumshoe.ui :as ui]))

(deftest valid-choice-test
  (testing "accepts a candidate"
    (is (interact/valid-choice? ["a" "b"] "a")))
  (testing "rejects a non-candidate"
    (is (not (interact/valid-choice? ["a" "b"] "c"))))
  (testing "rejects nil"
    (is (not (interact/valid-choice? ["a" "b"] nil)))))

(deftest choose-one-test
  (testing "returns nil when there is nothing to choose from"
    (is (nil? (interact/choose-one "Node" [] "worker-1"))))
  (testing "uses a valid provided value without interaction"
    (is (= "worker-1" (interact/choose-one "Node" ["worker-1" "worker-2"] "worker-1")))))

(deftest choose-one-seeds-picker-test
  (let [calls (atom [])]
    (with-redefs [fuzzy/select-single (fn [& args] (swap! calls conj (vec args)) nil)]
      (testing "a typed near-miss seeds the picker query and forbids auto-accept"
        (reset! calls [])
        (interact/choose-one "Node" ["worker-1" "worker-2"] "worker-9")
        (is (= [["Node" ["worker-1" "worker-2"] {:query "worker-9" :auto-select? false :preview nil}]] @calls)
            "the near-miss name seeds the fuzzy query, and auto-select? is false so it never resolves silently"))
      (testing "no provided value opens the picker without a seed (auto-select left on)"
        (reset! calls [])
        (interact/choose-one "Node" ["worker-1" "worker-2"] nil)
        (is (= [["Node" ["worker-1" "worker-2"] {:preview nil}]] @calls)
            "with nothing typed there is no seed to guard, so the plain interactive pick is used"))
      (testing "a declared preview command is passed through to the picker"
        (reset! calls [])
        (interact/choose-one "Node" ["worker-1" "worker-2"] nil "kubectl describe node {}")
        (is (= "kubectl describe node {}" (:preview (last (first @calls))))
            "the book's :preview reaches fzf so the operator sees the node before picking"))
      (testing "candidates are sorted before they reach the picker"
        (reset! calls [])
        (interact/choose-one "Node" ["worker-2" "worker-1"] "worker")
        (is (= ["worker-1" "worker-2"] (second (first @calls))))))))

(deftest choose-one-echoes-selection-test
  (testing "a resolved pick is echoed to the terminal so the transcript shows it"
    (let [err (java.io.StringWriter.)]
      (binding [*err* err]
        (interact/choose-one "Namespace" ["moodle-a" "moodle-b"] "moodle-a"))
      (is (re-find #"Namespace" (str err)))
      (is (re-find #"moodle-a" (str err))
          "the chosen value appears on stderr, not only in selections.edn"))))

(deftest choose-many-test
  (testing "returns nil when there is nothing to choose from"
    (is (nil? (interact/choose-many "Certificate" [] ["a"]))))
  (testing "uses valid provided values without interaction"
    (is (= ["a" "b"] (interact/choose-many "Certificate" ["a" "b" "c"] ["a" "b"])))))

(deftest choose-namespaced-test
  (testing "uses valid namespace and name flags without interaction"
    (is (= "monitoring/prometheus"
           (interact/choose-namespaced "Service"
                                       ["monitoring/prometheus" "loki/loki"]
                                       "monitoring"
                                       "prometheus")))))

(deftest confirmation-message-test
  (testing "states the action, the target, and every item"
    (is (= (str "This will delete a PersistentVolumeClaim on 'kube.example.org':\n"
                "  - moodle/data\n"
                "  - moodle/cache")
           (interact/confirmation-message {:action "delete a PersistentVolumeClaim"
                                           :target "kube.example.org"
                                           :items ["moodle/data" "moodle/cache"]})))))

(defn- confirm-with
  "Runs confirm! on `request` with `typed` at the terminal (nil for an immediate EOF),
   gum installed and a UI backend whose :confirm approves. Returns the verdict
   and what reached the backend and gum, so a test can show a destructive change
   never takes the yes/no path."
  [request typed]
  (let [backend-calls (atom 0)
        gum-calls (atom [])
        record (outcome/fresh)]
    (with-redefs [ui/backend (fn [op] (when (= :confirm op) (fn [] (swap! backend-calls inc) true)))
                  command/installed? (constantly true)]
      (shell/with-runner (commands/streaming (fn [& args] (swap! gum-calls conj (vec args)) 0) shell/*runner*)
        (binding [*err* (java.io.StringWriter.)
                  outcome/*record* record]
          (let [approved (stdout/with-terminal (fake/terminal {:tty {:stdin true :stderr true}})
                           (console/with-console (prompt-fake/console [(or typed :eof)])
                             (interact/confirm! request)))]
            {:approved approved
             :backend @backend-calls
             :gum @gum-calls
             :record @record}))))))

(def ^:private destructive
  {:action "delete a PersistentVolumeClaim" :target "kube.example.org"
   :items ["moodle/data"] :destructive? true})

(deftest a-destructive-change-approves-only-on-the-typed-word-yes
  (doseq [typed ["yes\n" "  YES \n" "Yes\n"]]
    (testing (pr-str typed)
      (is (true? (:approved (confirm-with destructive typed))))))
  (doseq [typed ["y\n" "no\n" "n\n" "\n" "yess\n" "ye\n" nil]]
    (testing (pr-str typed)
      (let [{:keys [approved record]} (confirm-with destructive typed)]
        (is (false? approved))
        (is (some? (:aborted record)) "a declined confirmation records the run as aborted")))))

(deftest a-destructive-change-never-goes-to-the-backend-or-gum
  (doseq [typed ["yes\n" "n\n" nil]]
    (testing (pr-str typed)
      (let [{:keys [backend gum]} (confirm-with destructive typed)]
        (is (zero? backend) "an approving UI backend is never asked")
        (is (empty? gum) "gum's yes/no picker is never run")))))

(deftest a-non-destructive-change-goes-to-the-backend
  (let [{:keys [approved backend gum]} (confirm-with (dissoc destructive :destructive?) "n\n")]
    (is (true? approved) "the backend's answer decides, not stdin")
    (is (= 1 backend))
    (is (empty? gum))))

;; --- the destructive picker, an estate opt-in -------------------------------

(defn- ask-with
  "Runs confirm! on `request` with everything around it faked: env.edn's
   :confirmations setting (`setting`), the active UI backend (`backend`, a
   function of whatever arguments it receives, plus `options?` for its
   :confirm-options? declaration), whether gum is installed (`gum?`), whether
   the operator is at a terminal (`attended?`) and what is typed there.
   Returns the verdict, every call that reached the backend and gum, what was
   printed to stderr or shown at the terminal, the outcome record and the
   selections recorded."
  [{:keys [request setting backend options? gum? attended? typed gum-exit config-fn]
    :or {gum? true attended? true gum-exit 0}}]
  (let [backend-calls (atom [])
        gum-calls (atom [])
        record (outcome/fresh)
        err (java.io.StringWriter.)
        terminal-console (prompt-fake/console [(or typed :eof)])
        before (count (interact/recorded-selections))
        value (or config-fn
                  (fn ([path] (when (= path interact/destructive-setting) setting))
                    ([path default] (if (= path interact/destructive-setting)
                                      (if (nil? setting) default setting)
                                      default))))]
    (with-redefs [config/value value
                  ui/backend (fn [op]
                               (case op
                                 :confirm (when backend
                                            (fn [& args] (swap! backend-calls conj (vec args)) (apply backend args)))
                                 :confirm-options? (when backend options?)
                                 nil))
                  command/installed? (fn [tool] (and gum? (= "gum" tool)))]
      (shell/with-runner (commands/streaming (fn [& args] (swap! gum-calls conj (vec args)) gum-exit) shell/*runner*)
        (binding [*err* err
                  outcome/*record* record]
          (let [approved (stdout/with-terminal (fake/terminal {:tty {:stdin attended? :stderr attended?}})
                           (console/with-console terminal-console
                             (interact/confirm! request)))]
            {:approved approved
             :backend @backend-calls
             :gum @gum-calls
             :err (str err (str/join (prompt-fake/shown terminal-console)))
             :record @record
             :selections (vec (drop before (interact/recorded-selections)))}))))))

(def ^:private fdb-delete
  {:action "delete 34 fdb rows" :target "leaf-1"
   :items ["aa:bb:cc:dd:ee:01" "aa:bb:cc:dd:ee:02"] :destructive? true})

(def ^:private approving-new-backend (fn [_opts] true))
(def ^:private approving-legacy-backend (fn [] true))

(deftest destructive-mode-is-picker-only-for-the-exact-keyword
  (is (= :picker (interact/destructive-mode :picker)))
  (doseq [setting [nil :typed "picker" 'picker true :Picker :pickers {:picker true} [:picker]]]
    (testing (pr-str setting)
      (is (= :typed (interact/destructive-mode setting))))))

(deftest the-opt-in-lives-under-top-level-confirmations
  (is (= [:confirmations :destructive] interact/destructive-setting)))

(deftest the-consequence-label-is-a-plain-yes-for-any-action
  (doseq [request [fdb-delete
                   {:action "delete a PersistentVolumeClaim" :items ["moodle/data"]}
                   {:action "delete a PersistentVolumeClaim"}
                   {:action "delete a PersistentVolumeClaim" :items []}
                   {:action "x"}
                   {:action (apply str "delete " (repeat 200 "x")) :items ["a" "b" "c"]}
                   {:action "delete everything" :items (mapv str (range 500))}
                   {:action "Löschen: ümlaut ✓"}]]
    (testing (pr-str (update request :action #(subs % 0 (min 40 (count %)))))
      (is (= "Yes" (interact/consequence-label request))))))

(deftest the-consequence-label-is-a-plain-yes-whatever-control-characters-the-action-holds
  (doseq [action ["delete \u001b[31meverything\u001b[0m"
                  "delete \u001b]0;pwned\u0007rows"
                  "delete a\nb\r\nc\td"
                  "delete d\u0000e\u007ff"
                  "delete gnp.\u202Eexe"
                  "delete x y\u200B"]]
    (testing (pr-str action)
      (is (= "Yes" (interact/consequence-label {:action action :items ["a" "b"]}))))))

(deftest a-request-without-an-action-has-no-consequence-label
  (doseq [action [nil "" "   " "\u001b[2J" "\n\t" "\u001b[0m "]]
    (doseq [items [nil [] ["x"] ["x" "y"]]]
      (testing (pr-str action items)
        (is (nil? (interact/consequence-label {:action action :items items})))))))

(deftest printable-leaves-ordinary-text-alone
  (is (= "delete the fdb rows naming a VTEP - frames stop" (text/printable "delete the fdb rows naming a VTEP - frames stop")))
  (is (= "Löschen: ümlaut ✓" (text/printable "Löschen: ümlaut ✓"))))

(deftest by-default-a-destructive-action-asks-for-the-typed-word-whatever-the-backend
  (doseq [[setting what] [[nil "unset"] [:typed ":typed"] ["picker" "a string"] [true "true"]]
          [backend options? label] [[nil nil "gum only"]
                                    [approving-new-backend true "a backend honouring options"]
                                    [approving-legacy-backend nil "a legacy backend"]]]
    (testing (str what " with " label)
      (let [declined (ask-with {:request fdb-delete :setting setting :backend backend :options? options? :typed "n\n"})
            approved (ask-with {:request fdb-delete :setting setting :backend backend :options? options? :typed "yes\n"})]
        (is (false? (:approved declined)) "an approving backend or gum does not answer")
        (is (true? (:approved approved)) "the typed word does")
        (is (empty? (:backend declined)))
        (is (empty? (:gum declined)))
        (is (str/includes? (:err declined) "Type 'yes' to proceed"))))))

(deftest an-opted-in-destructive-action-asks-gum-with-no-selected-and-a-plain-yes
  (let [{:keys [approved gum backend err]} (ask-with {:request fdb-delete :setting :picker :typed "n\n"})]
    (is (true? approved) "gum's answer decides, not stdin")
    (is (empty? backend))
    (is (= [["gum" "confirm" "--default=false" "--timeout=0s"
             "--affirmative=Yes" "--negative=No" "Proceed?"]]
           gum))
    (is (str/includes? err "This will delete 34 fdb rows on 'leaf-1':")
        "the summary above the picker names the action the option no longer repeats")
    (is (str/includes? err "  - aa:bb:cc:dd:ee:02"))
    (is (not (str/includes? err "Type 'yes' to proceed")))))

(deftest an-opted-in-destructive-action-is-declined-when-gum-says-no
  (let [{:keys [approved record gum]} (ask-with {:request fdb-delete :setting :picker :gum-exit 1 :typed "yes\n"})]
    (is (false? approved) "a typed yes on stdin does not override gum's No")
    (is (= 1 (count gum)))
    (is (some? (:aborted record)))))

(deftest an-opted-in-destructive-action-goes-to-a-backend-honouring-the-options
  (let [{:keys [approved backend gum]} (ask-with {:request fdb-delete :setting :picker
                                                   :backend approving-new-backend :options? true
                                                   :typed "n\n"})]
    (is (true? approved))
    (is (empty? gum) "a backend overriding :confirm replaces gum")
    (is (= [[{:prompt "Proceed?" :affirmative "Yes" :negative "No"
              :default false :destructive? true}]]
           backend))))

(deftest a-backend-must-answer-true-to-approve
  (doseq [answer [nil "yes" 1 :yes]]
    (testing (pr-str answer)
      (is (false? (:approved (ask-with {:request fdb-delete :setting :picker
                                        :backend (fn [_] answer) :options? true})))))))

(deftest an-opted-in-destructive-action-with-a-legacy-backend-asks-for-the-typed-word
  (doseq [options? [nil false "true" 1]]
    (testing (pr-str options?)
      (let [declined (ask-with {:request fdb-delete :setting :picker :backend approving-legacy-backend
                                :options? options? :typed "n\n"})]
        (is (false? (:approved declined)))
        (is (empty? (:backend declined)) "the legacy backend may ignore a default of No, so it is never asked")
        (is (empty? (:gum declined)) "gum is not asked behind the operator's chosen backend")
        (is (str/includes? (:err declined) "Type 'yes' to proceed"))
        (is (true? (:approved (ask-with {:request fdb-delete :setting :picker :backend approving-legacy-backend
                                         :options? options? :typed "yes\n"}))))))))

(deftest an-opted-in-destructive-action-with-no-picker-asks-for-the-typed-word
  (let [declined (ask-with {:request fdb-delete :setting :picker :gum? false :typed "y\n"})]
    (is (false? (:approved declined)))
    (is (empty? (:gum declined)))
    (is (str/includes? (:err declined) "Type 'yes' to proceed")))
  (is (true? (:approved (ask-with {:request fdb-delete :setting :picker :gum? false :typed "yes\n"})))))

(deftest an-opted-in-destructive-action-away-from-a-terminal-asks-for-the-typed-word
  (doseq [[backend options?] [[nil nil] [approving-new-backend true]]]
    (testing (if backend "with a backend" "with gum")
      (let [declined (ask-with {:request fdb-delete :setting :picker :backend backend :options? options?
                                :attended? false :typed "n\n"})]
        (is (false? (:approved declined)))
        (is (empty? (:gum declined)))
        (is (empty? (:backend declined)))))))

(deftest an-opted-in-destructive-action-without-an-action-asks-for-the-typed-word
  (let [declined (ask-with {:request (assoc fdb-delete :action "\u001b[0m ") :setting :picker :typed "n\n"})]
    (is (false? (:approved declined)))
    (is (empty? (:gum declined)) "a picker with no action to approve is not offered")
    (is (str/includes? (:err declined) "Type 'yes' to proceed")))
  (doseq [action [nil "" "  "]]
    (testing (pr-str action)
      (let [{:keys [approved gum backend err]} (ask-with {:request (assoc fdb-delete :action action) :setting :picker
                                                           :backend approving-new-backend :options? true
                                                           :typed "n\n"})]
        (is (false? approved) "an approving backend cannot stand in for the typed word")
        (is (empty? gum))
        (is (empty? backend))
        (is (str/includes? err "Type 'yes' to proceed"))))))

(deftest an-opted-in-destructive-action-with-one-item-or-none-asks-gum-with-a-plain-yes
  (doseq [items [nil [] ["moodle/data"]]]
    (testing (pr-str items)
      (let [{:keys [gum]} (ask-with {:request (assoc fdb-delete :items items) :setting :picker})]
        (is (= [["gum" "confirm" "--default=false" "--timeout=0s"
                 "--affirmative=Yes" "--negative=No" "Proceed?"]]
               gum))))))

(deftest non-destructive-confirmations-are-unchanged-by-the-opt-in
  (doseq [setting [nil :picker]]
    (testing (pr-str setting)
      (let [change (dissoc fdb-delete :destructive?)]
        (testing "a legacy backend is called with no arguments"
          (let [{:keys [approved backend gum]} (ask-with {:request change :setting setting
                                                          :backend approving-legacy-backend :typed "n\n"})]
            (is (true? approved))
            (is (= [[]] backend))
            (is (empty? gum))))
        (testing "gum is asked exactly as before"
          (let [{:keys [approved gum]} (ask-with {:request change :setting setting :typed "n\n"})]
            (is (true? approved))
            (is (= [["gum" "confirm" "--default=false" "Proceed?"]] gum))))
        (testing "without a picker the typed word decides"
          (is (false? (:approved (ask-with {:request change :setting setting :gum? false :typed "n\n"}))))
          (is (true? (:approved (ask-with {:request change :setting setting :gum? false :typed "yes\n"})))))))))

(deftest a-non-destructive-change-gives-an-options-backend-a-plain-yes
  (let [{:keys [backend]} (ask-with {:request (dissoc fdb-delete :destructive?) :setting :picker
                                     :backend approving-new-backend :options? true})]
    (is (= [[{:prompt "Proceed?" :affirmative "Yes" :negative "No" :default false :destructive? false}]]
           backend))))

(deftest every-destructive-path-prints-the-destructive-banner
  (doseq [[label opts] [["default, typed" {}]
                        ["opted in, gum" {:setting :picker}]
                        ["opted in, options backend" {:setting :picker :backend approving-new-backend :options? true}]
                        ["opted in, legacy backend" {:setting :picker :backend approving-legacy-backend}]
                        ["opted in, no picker" {:setting :picker :gum? false}]
                        ["opted in, no terminal" {:setting :picker :attended? false}]
                        ["opted in, no action" {:setting :picker :request (assoc fdb-delete :action "")}]]]
    (testing label
      (let [{:keys [err]} (ask-with (merge {:request fdb-delete :typed "n\n"} opts))]
        (is (str/includes? err "DESTRUCTIVE ACTION - this cannot be undone automatically"))))))

(deftest a-book-cannot-enable-the-picker-from-its-request
  (doseq [extra [{:confirmations {:destructive :picker}}
                 {:destructive :picker}
                 {:picker? true}
                 {:confirm-mode :picker}
                 {:confirm {:confirmations {:destructive :picker}}}]]
    (testing (pr-str extra)
      (let [{:keys [approved gum backend]} (ask-with {:request (merge fdb-delete extra)
                                                      :backend approving-new-backend :options? true
                                                      :typed "n\n"})]
        (is (false? approved))
        (is (empty? gum))
        (is (empty? backend))))))

(deftest the-opt-in-is-read-from-the-top-level-only
  (testing "an environment or :defaults setting it does not enable the picker"
    (let [config {:environments {:staging {:confirmations {:destructive :picker}}}
                  :defaults {:confirmations {:destructive :picker}}}
          {:keys [approved gum]} (ask-with {:request fdb-delete :typed "n\n"
                                            :config-fn (fn ([path] (get-in config path))
                                                         ([path default] (get-in config path default)))})]
      (is (false? approved))
      (is (empty? gum)))))

(deftest the-recorded-outcome-is-unchanged
  (doseq [[label opts verdict] [["typed yes" {:typed "yes\n"} "approved"]
                                ["typed no" {:typed "n\n"} "aborted"]
                                ["gum yes" {:setting :picker} "approved"]
                                ["gum no" {:setting :picker :gum-exit 1} "aborted"]
                                ["backend yes" {:setting :picker :backend approving-new-backend :options? true} "approved"]
                                ["backend no" {:setting :picker :backend (fn [_] false) :options? true} "aborted"]]]
    (testing label
      (is (= [{:label "confirm: delete 34 fdb rows" :value verdict}]
             (:selections (ask-with (merge {:request fdb-delete} opts))))))))

(deftest only-a-terminal-on-stdin-and-stderr-counts-as-attended
  (let [attended? (fn [tty] (stdout/with-terminal (fake/terminal {:tty tty}) (#'interact/attended?)))]
    (is (true? (attended? {:stdin true :stderr true})))
    (is (false? (attended? {:stdin true :stderr false})) "a redirected stderr cannot draw a picker")
    (is (false? (attended? {:stdin false :stderr true})) "answers piped in are not an operator")
    (is (false? (attended? {})))))

(deftest a-typed-yes-from-a-pipe-never-approves-a-destructive-change
  (let [{:keys [approved err]} (ask-with {:request fdb-delete :attended? false :typed "yes\n"})]
    (is (false? approved) "nobody at a terminal cannot type the word")
    (is (str/includes? err "cannot ask for the typed 'yes'"))))

;; --- why an opted-in picker falls back to the typed word ---------------------------

(def ^:private picker-facts
  "The facts of a run where the opted-in picker is used through gum."
  {:setting :picker :label "Yes" :attended? true :backend? false :confirm-options? nil :gum? true})

(deftest picker-fallback-names-each-reason-the-picker-is-kept-away
  (is (= :no-action (interact/picker-fallback (assoc picker-facts :label nil))))
  (is (= :unattended (interact/picker-fallback (assoc picker-facts :attended? false))))
  (is (= :no-gum (interact/picker-fallback (assoc picker-facts :gum? false))))
  (doseq [options? [nil false "true" 1]]
    (testing (pr-str options?)
      (is (= :backend-without-default
             (interact/picker-fallback (assoc picker-facts :backend? true :confirm-options? options? :gum? nil)))))))

(deftest picker-fallback-is-nil-when-the-picker-is-used
  (is (nil? (interact/picker-fallback picker-facts)) "gum")
  (is (nil? (interact/picker-fallback (assoc picker-facts :backend? true :confirm-options? true :gum? nil)))
      "a backend honouring the options")
  (is (nil? (interact/picker-fallback (assoc picker-facts :backend? true :confirm-options? true :gum? false)))
      "gum is not needed behind a backend that honours the options"))

(deftest picker-fallback-is-nil-when-the-estate-never-asked-for-the-picker
  (doseq [setting [nil :typed]
          facts [picker-facts (assoc picker-facts :gum? false) (assoc picker-facts :attended? false :label nil)]]
    (testing (pr-str setting facts)
      (is (nil? (interact/picker-fallback (assoc facts :setting setting)))))))

(deftest picker-fallback-names-a-setting-that-is-no-mode
  (doseq [setting ["picker" 'picker true :Picker :pickers {:picker true} [:picker]]]
    (testing (pr-str setting)
      (is (= :unknown-setting (interact/picker-fallback (assoc picker-facts :setting setting)))
          "the typed word stays, and the setting is named rather than silently ignored"))))

(deftest picker-fallback-reports-the-first-reason-in-the-order-it-is-asked
  (is (= :no-action (interact/picker-fallback (assoc picker-facts :label nil :attended? false :gum? false))))
  (is (= :unattended (interact/picker-fallback (assoc picker-facts :attended? false :gum? false))))
  (is (= :unattended (interact/picker-fallback (assoc picker-facts :attended? false :backend? true :confirm-options? false)))))

(deftest every-fallback-line-names-its-reason
  (doseq [[reason text] interact/picker-fallback-reasons]
    (testing reason
      (let [line (interact/picker-fallback-line reason :picker)]
        (is (str/includes? line text))
        (is (str/includes? line "asking for the typed word"))
        (is (not (str/includes? line "\n")) "one line"))))
  (is (str/includes? (interact/picker-fallback-line :unknown-setting "picker") ":destructive \"picker\""))
  (is (= 4 (count interact/picker-fallback-reasons))))

(defn- fallback-lines
  [err]
  (filter #(or (str/includes? % "is not used here") (str/includes? % "names no confirmation mode"))
          (str/split-lines err)))

(defn- before-the-prompt?
  [err text]
  (let [at (str/index-of err text)
        prompt (str/index-of err "Type 'yes' to proceed")]
    (boolean (and at prompt (< at prompt)))))

(deftest an-opted-in-destructive-action-without-gum-says-so-before-the-typed-word
  (let [{:keys [approved err gum]} (ask-with {:request fdb-delete :setting :picker :gum? false :typed "yes\n"})]
    (is (true? approved) "the typed word still decides")
    (is (empty? gum))
    (is (= 1 (count (fallback-lines err))) err)
    (is (before-the-prompt? err "gum is not installed") err)))

(deftest an-opted-in-destructive-action-with-a-legacy-backend-says-so-before-the-typed-word
  (let [{:keys [approved err backend]} (ask-with {:request fdb-delete :setting :picker
                                                   :backend approving-legacy-backend :options? nil :typed "n\n"})]
    (is (false? approved))
    (is (empty? backend))
    (is (= 1 (count (fallback-lines err))) err)
    (is (before-the-prompt? err "cannot start the picker on No") err)))

(deftest an-opted-in-destructive-action-without-an-action-says-so-before-the-typed-word
  (let [{:keys [err]} (ask-with {:request (assoc fdb-delete :action "  ") :setting :picker :typed "n\n"})]
    (is (= 1 (count (fallback-lines err))) err)
    (is (before-the-prompt? err "names no action for the picker to approve") err)))

(deftest an-opted-in-destructive-action-away-from-a-terminal-says-why
  (let [{:keys [approved err]} (ask-with {:request fdb-delete :setting :picker :attended? false :typed "yes\n"})]
    (is (false? approved) "nobody at a terminal cannot approve")
    (is (= 1 (count (fallback-lines err))) err)
    (is (str/includes? err "nobody is at a terminal to use it") err)
    (is (< (str/index-of err "nobody is at a terminal to use it")
           (str/index-of err "cannot ask for the typed 'yes'"))
        "the reason comes before the refusal to ask")))

(deftest a-misspelt-picker-setting-is-named-before-the-typed-word
  (let [{:keys [err gum]} (ask-with {:request fdb-delete :setting "picker" :typed "n\n"})]
    (is (empty? gum) "a misspelling keeps the typed word")
    (is (= 1 (count (fallback-lines err))) err)
    (is (before-the-prompt? err "names no confirmation mode") err)))

(deftest a-run-that-uses-the-picker-prints-no-fallback-line
  (testing "gum"
    (let [{:keys [err gum]} (ask-with {:request fdb-delete :setting :picker})]
      (is (= 1 (count gum)))
      (is (empty? (fallback-lines err)) err)))
  (testing "a backend declaring :confirm-options?"
    (let [{:keys [err backend gum]} (ask-with {:request fdb-delete :setting :picker
                                               :backend approving-new-backend :options? true})]
      (is (= 1 (count backend)))
      (is (empty? gum))
      (is (empty? (fallback-lines err)) err))))

(deftest an-estate-that-never-asked-for-the-picker-sees-no-fallback-line
  (doseq [setting [nil :typed]
          gum? [true false]]
    (testing (pr-str setting gum?)
      (let [{:keys [err]} (ask-with {:request fdb-delete :setting setting :gum? gum? :typed "n\n"})]
        (is (str/includes? err "Type 'yes' to proceed"))
        (is (empty? (fallback-lines err)) err)))))

(deftest a-non-destructive-change-never-prints-a-fallback-line
  (let [{:keys [err]} (ask-with {:request (dissoc fdb-delete :destructive?) :setting :picker :gum? false :typed "yes\n"})]
    (is (empty? (fallback-lines err)) err)))

(defn- with-select-backend
  "Calls f with the active UI backend's :select-one answering through
   `select-one` (a legacy charm-like one returns a lone value whatever the
   query), :select-options? set to `options?`, and nobody at the terminal.
   Returns [result stderr]."
  [select-one options? f]
  (let [err (java.io.StringWriter.)
        result (binding [*err* err]
                 (with-redefs [ui/backend (fn [op] (case op :select-one select-one :select-options? options? nil))]
                   (stdout/with-terminal (fake/terminal {:tty {:stdin false :stderr false}}) (f))))]
    [result (str err)]))

(deftest a-mistyped-target-is-never-auto-accepted-by-a-legacy-backend
  (let [calls (atom 0)
        legacy (fn [_ values _] (swap! calls inc) (when (= 1 (count values)) (first values)))]
    (let [[result err] (with-select-backend legacy nil #(interact/choose-one "Node" ["worker-1"] "worker-9"))]
      (is (nil? result))
      (is (zero? @calls) "the undeclared backend is never asked")
      (is (str/includes? err "does not declare :select-options?")))
    (is (nil? (first (with-select-backend legacy nil
                       #(interact/choose-namespaced "Prometheus" ["monitoring/k8s"] "monitoring" "typo")))))
    (testing "a pick that may auto-select still reaches the legacy backend with the query"
      (is (= "worker-1" (first (with-select-backend legacy nil #(fuzzy/select-single "Node" ["worker-1"] "w")))))
      (is (pos? @calls)))))

(deftest a-declaring-backend-receives-the-options-map
  (let [seen (atom nil)
        declaring (fn [_ _ opts] (reset! seen opts) nil)]
    (with-select-backend declaring true #(interact/choose-one "Node" ["worker-1"] "worker-9"))
    (is (= {:query "worker-9" :auto-select? false :preview nil} @seen))))
