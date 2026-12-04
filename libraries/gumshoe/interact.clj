;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns gumshoe.interact
  "Interactive selection and the second-step verification for risky actions.

   Every runbook resolves its target the same way: a valid CLI flag value is
   used as-is, anything else falls back to fuzzy selection. Every change to a
   running system is confirmed by the user before it happens."
  (:require [briko.prompt :as prompt]
            [briko.text :as text]
            [clojure.string :as str]
            [gumshoe.command :as command]
            [gumshoe.console :as console]
            [gumshoe.config :as config]
            [gumshoe.fuzzy-finder :as fuzzy]
            [gumshoe.shell :as shell]
            [gumshoe.outcome :as outcome]
            [gumshoe.stdout :as stdout]
            [gumshoe.theme :as theme]
            [gumshoe.ui :as ui]))

;; Every resolved selection is recorded so a book's recording can show exactly
;; what the operator picked, whether by flag or interactively.
(def ^:private selections (atom []))

(defn recorded-selections
  "The label/value pairs chosen so far this run, in order."
  []
  @selections)

(defn- record-only!
  "Appends a resolved selection to the run's audit list without echoing it - for a
   selection that already has its own visible output (a confirmation prints a
   banner and the approve/abort verdict)."
  [label value]
  (when (some? value)
    (swap! selections conj {:label label :value value}))
  value)

(defn- record-selection!
  "Records a resolved selection and echoes it to the terminal, so an interactive
   fuzzy pick leaves a visible trace in the run's transcript - not only in the
   recording's selections.edn. Returns the value so it composes in a threading
   position."
  [label value]
  (when (some? value)
    (stdout/selected label value))
  (record-only! label value))

(defn ask-line
  "Asks question at the terminal and returns the trimmed answer, or nil for
   an empty one, the end of input, an answer briko.prompt refuses, or nobody
   at a terminal to answer."
  [question]
  (try
    (not-empty (str/trim (prompt/ask question (console/options))))
    (catch clojure.lang.ExceptionInfo e
      (if (prompt/refusal? e) nil (throw e)))))

(defn ask-text
  "Prompts for a free-text value. The question is always printed to the terminal
   first, so it is visible no matter which input tool answers it - gum's input
   box (whose widget renders to stderr, which must stay on the terminal) when
   available, a line read from the terminal otherwise. Returns nil for an empty
   answer. The value is recorded like any other selection."
  [label prompt]
  (binding [*out* *err*] (println prompt) (flush))
  (record-selection!
   label
   (if-let [ask (ui/backend :ask-text)]
     (ask prompt)
     (if (command/installed? "gum")
       (shell/capture-line "gum" "input" "--prompt" (str (theme/glyph :info) " "))
       (ask-line (theme/glyph :info))))))

(defn valid-choice?
  "Whether choice is one of candidates."
  [candidates choice]
  (boolean (some #(= choice %) candidates)))

(defn choose-one
  "Resolves a single item: a valid provided value is used as-is, anything else
   falls back to interactive selection. A provided value that is not an exact
   match seeds the picker's fuzzy query, so a near-miss (a typo or a partial name)
   surfaces the intended candidate - but it is never auto-accepted, so the
   operator confirms the highlighted row rather than a typo resolving to a
   different resource. An optional `preview` is a shell command (its `{}` is the
   highlighted candidate) fzf renders in a side pane, so the operator sees what a
   pick means before committing. Returns nil when nothing was chosen."
  ([label candidates provided] (choose-one label candidates provided nil))
  ([label candidates provided preview]
   (record-selection!
    label
    (cond
      (empty? candidates)
      nil

      (valid-choice? candidates provided)
      provided

      :else
      (do (when provided
            (stdout/warn (format "%s '%s' is not a valid choice, please select one" label provided)))
          (if-let [seed (some-> provided str not-empty)]
            (fuzzy/select-single label (sort candidates) {:query seed :auto-select? false :preview preview})
            (fuzzy/select-single label (sort candidates) {:preview preview})))))))

(defn choose-many
  "Resolves multiple items: valid provided values are used as-is, anything else
   falls back to interactive multi-selection. Returns nil/empty when nothing was chosen."
  [label candidates provided]
  (record-selection!
   label
   (cond
     (empty? candidates)
     nil

     (and (seq provided) (every? (partial valid-choice? candidates) provided))
     provided

     :else
     (do (when (seq provided)
           (stdout/warn (format "%s %s contains invalid choices, please select" label (vec provided))))
         (fuzzy/select-multi label (sort candidates))))))

(defn choose-namespaced
  "Resolves one namespace/name pair from flags plus interactive selection.
   Candidates are 'namespace/name' strings; whichever flag is given narrows
   the selection."
  [label candidates namespace-flag name-flag]
  (let [provided (when (and namespace-flag name-flag)
                   (str namespace-flag "/" name-flag))
        filtered (cond->> candidates
                   namespace-flag (filter #(str/starts-with? % (str namespace-flag "/")))
                   name-flag (filter #(str/ends-with? % (str "/" name-flag))))]
    (if (and (seq candidates) (empty? filtered))
      (do (stdout/warn (format "no %s matches the given flags, please select from all instead" label))
          (choose-one label candidates provided))
      (choose-one label filtered provided))))

(defn confirmation-message
  "Pure rendering of the confirmation summary shown before a change."
  [{:keys [action target items]}]
  (str/join "\n" (concat [(format "This will %s on '%s':" action target)]
                         (map #(str "  - " %) items))))

(defn- typed-yes?
  "The strong ritual: the operator types the literal word at the terminal.
   Nobody at a terminal (a pipe, cron) cannot approve, so an answer piped
   into stdin never stands in for a person."
  []
  (try
    (prompt/typed? "Type 'yes' to proceed:" "yes" (console/options))
    (catch clojure.lang.ExceptionInfo e
      (if (prompt/refusal? e)
        (do (stdout/error (str "cannot ask for the typed 'yes': " (ex-message e)))
            false)
        (throw e)))))

(defn- gum-yes?
  "Arrow-key yes/no via gum, defaulting to No."
  []
  (zero? (shell/run-with-output "gum" "confirm" "--default=false" "Proceed?")))

;; --- the destructive picker, an estate opt-in -------------------------------

(def destructive-setting
  "Where env.edn opts an estate in to the picker for destructive actions:
   top-level `:confirmations {:destructive :picker}`. Read with config/value,
   never per environment and never from the request, so neither a book nor the
   cluster a run points at can change how a destructive action is confirmed."
  [:confirmations :destructive])

(defn destructive-mode
  "Pure: how a destructive action is confirmed for an env.edn setting - :picker
   only for exactly the keyword :picker, :typed for anything else, an absent,
   misspelt or mistyped value included, so a mistake keeps the typed word."
  [setting]
  (if (= :picker setting) :picker :typed))

(defn consequence-label
  "Pure: the affirmative option of a destructive picker - a plain \"Yes\" when
   the request names an action, whatever its text or the number of its items,
   or nil when it names none (nothing printable once control characters are
   stripped, see printable), which leaves the picker nothing to approve and
   keeps the typed word. The confirmation summary above the picker states the
   whole action and every item, so the option does not repeat them."
  [{:keys [action]}]
  (when-not (str/blank? (text/printable action))
    "Yes"))

(defn- attended?
  "Whether the operator answers at a terminal (see gumshoe.stdout/attended?)."
  []
  (stdout/attended?))

(defn- confirm-options
  "The options map a backend declaring :confirm-options? receives."
  [destructive? affirmative]
  {:prompt "Proceed?"
   :affirmative affirmative
   :negative "No"
   :default false
   :destructive? destructive?})

(defn- gum-destructive-yes?
  "gum's picker for a destructive action: No selected, the affirmative option
   from consequence-label, and no timeout, so an inherited GUM_CONFIRM_TIMEOUT
   can never answer for the operator."
  [affirmative]
  (zero? (shell/run-with-output "gum" "confirm" "--default=false" "--timeout=0s"
                                (str "--affirmative=" affirmative) "--negative=No"
                                "Proceed?")))

(def picker-fallback-reasons
  "Why a destructive confirmation the estate asked to take with the picker
   asks for the typed word instead, by the key picker-fallback returns. Each
   is a property of this run, never of env.edn, so the line that names it
   tells an operator the setting took effect and was declined here."
  {:no-action "the request names no action for the picker to approve"
   :unattended "nobody is at a terminal to use it"
   :backend-without-default "the UI backend does not declare :confirm-options?, so it cannot start the picker on No"
   :no-gum "gum is not installed"})

(defn picker-fallback
  "Pure: why a destructive confirmation falls back from the picker to the
   typed word, as a key of picker-fallback-reasons, or nil when it does not
   fall back: the picker is used, or the estate never asked for it (an
   absent setting or :typed). A setting that is neither :picker nor :typed
   (a misspelling, a string) is :unknown-setting: it keeps the typed word,
   as destructive-mode decides, and is named so it does not read as one
   that took effect. The checks run in the order destructive-approved?
   asks them, so the reason is the first one that kept the picker away.

   facts: :setting the env.edn value, :label consequence-label's result,
   :attended? whether the operator is at a terminal, :backend? whether a UI
   backend overrides :confirm, :confirm-options? its declaration, :gum?
   whether gum is installed (read only when no backend overrides
   :confirm)."
  [{:keys [setting label attended? backend? confirm-options? gum?]}]
  (cond
    (contains? #{nil :typed} setting) nil
    (not= :picker (destructive-mode setting)) :unknown-setting
    (nil? label) :no-action
    (not attended?) :unattended
    backend? (when-not (true? confirm-options?) :backend-without-default)
    gum? nil
    :else :no-gum))

(defn picker-fallback-line
  "Pure: the one line printed before the typed word when the estate's
   picker setting does not take effect for this confirmation, for a reason
   picker-fallback returned and the env.edn setting."
  [reason setting]
  (if (= :unknown-setting reason)
    (format "env.edn sets :confirmations {:destructive %s}, which names no confirmation mode (:picker or :typed) - asking for the typed word"
            (pr-str setting))
    (format "the destructive picker env.edn asks for is not used here: %s - asking for the typed word"
            (get picker-fallback-reasons reason (name reason)))))

(defn- destructive-approved?
  "Asks for a destructive action. The typed word is the default and the
   fallback; the picker is used only when the estate opted in, the request
   names an action, the operator is at a terminal and a picker can honour
   a default of No: a backend declaring :confirm-options?, or gum when no
   backend overrides :confirm. A backend that does not declare it may ignore
   the default, so it gets the typed word, as does every other case. When
   the estate asked for the picker and gets the typed word, one line before
   the prompt says why (picker-fallback); a run that uses the picker, or an
   estate that never asked for it, prints nothing extra."
  [request]
  (let [setting (config/value destructive-setting)
        label (consequence-label request)
        backend (ui/backend :confirm)
        fallback (picker-fallback {:setting setting
                                   :label label
                                   :attended? (attended?)
                                   :backend? (some? backend)
                                   :confirm-options? (when backend (ui/backend :confirm-options?))
                                   :gum? (when-not backend (command/installed? "gum"))})]
    (cond
      fallback (do (stdout/warn (picker-fallback-line fallback setting))
                   (typed-yes?))
      (not= :picker (destructive-mode setting)) (typed-yes?)
      backend (true? (backend (confirm-options true label)))
      :else (gum-destructive-yes? label))))

(defn- change-approved?
  "Asks for a change that is not destructive: the backend's yes/no, gum's, or
   the typed word."
  []
  (if-let [backend (ui/backend :confirm)]
    (if (true? (ui/backend :confirm-options?))
      (true? (backend (confirm-options false "Yes")))
      (backend))
    (if (command/installed? "gum")
      (gum-yes?)
      (typed-yes?))))

(defn rehearsing?
  "Whether this run is a --dry-run. The harness binds gumshoe.flow/*dry-run*,
   and flow requires this namespace, so the var is looked up at call time; a
   run that never loaded flow cannot have bound it."
  []
  (boolean (some-> (resolve 'gumshoe.flow/*dry-run*) deref)))

(defn- refuse-rehearsal!
  "A confirmation reached under --dry-run belongs to a change that runs
   outside a plan, so nothing can show it without running it. Its summary
   is shown, it is never answered yes, and the book stops there. The run
   records that the book supports no dry run (outcome/unsupported-rehearsal!)
   rather than an abort: the rehearsal did all it can, so it exits 0 unless
   something else it recorded fails it."
  [request]
  (stdout/print-banner stdout/blue "🔍 DRY RUN - nothing will be changed")
  (stdout/err-println (confirmation-message request))
  (record-only! (str "confirm: " (:action request)) "not asked under --dry-run")
  (outcome/unsupported-rehearsal! (:action request))
  (stdout/warn "this book does not support a dry run - nothing was run")
  false)

(defn- ask!
  "Shows the confirmation of request on stderr and asks the operator to
   approve it: the typed word for a destructive action unless the estate opts
   in to a picker that can honour it, a yes/no from the backend or gum for any
   other change. Records the verdict; a declined change is recorded as
   aborted and reported on stderr. Returns whether the operator approved."
  [{:keys [destructive?] :as request}]
  (if destructive?
    (stdout/print-banner stdout/red "💥 DESTRUCTIVE ACTION - this cannot be undone automatically")
    (stdout/banner :finding "You are about to change a running system"))
  (stdout/err-println (confirmation-message request))
  ;; A destructive action asks for the typed word 'yes' unless env.edn opts the
  ;; estate in to the picker, and even then only where a picker can start on No
  ;; below a summary naming the action; everywhere else the typed word stays. Other changes take the backend's or gum's yes/no.
  (let [approved (if destructive?
                   (destructive-approved? request)
                   (change-approved?))]
    (record-only! (str "confirm: " (:action request)) (if approved "approved" "aborted"))
    (or approved
        (do (outcome/aborted! "declined at the confirmation")
            (stdout/error "aborted, this change was not made")
            false))))

(defn confirm!
  "Second verification before touching a running system: states exactly what
   is about to happen and asks for approval. Destructive actions require the
   literal word 'yes', unless env.edn sets `:confirmations {:destructive
   :picker}`: then a Yes/No picker that starts on No asks instead, below the
   summary of the action, where one is available at a terminal. Other changes use the UI
   backend's or gum's yes/no picker when there is one. Returns true only when
   the user approves.

   Under --dry-run it shows the summary, asks nothing and returns false, so
   a book whose change is gated only by this confirmation never acts in a
   rehearsal; the run banners that the book supports no dry run and exits 0
   when nothing else failed it. A change
   that can be shown runs through gumshoe.flow/change! with an :effect plan,
   whose dry run never reaches this function."
  [request]
  (if (rehearsing?)
    (refuse-rehearsal! request)
    (ask! request)))
