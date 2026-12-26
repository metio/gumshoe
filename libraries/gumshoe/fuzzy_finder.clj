;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns gumshoe.fuzzy-finder
  "Fuzzy selection through briko.finder: fzf with gumshoe's style where it is
   installed, sk where only that is, else a numbered list read at the
   terminal. Each candidate is shown as one printable row and a pick is
   mapped back by position, so a name holding a line break or an escape
   sequence can neither split a row nor answer as another candidate. ESC
   selects nothing, and a run with nobody at a terminal selects nothing with
   a warning instead of drawing a picker nobody sees."
  (:require [babashka.fs :as fs]
            [briko.finder :as finder]
            [gumshoe.console :as console]
            [gumshoe.shell :as shell]
            [gumshoe.stdout :as stdout]
            [gumshoe.ui :as ui]))

(def ^:private style
  ["--height=40%" "--reverse" "--cycle" "--border=rounded" "--info=inline"
   "--pointer=▶" "--marker=✓"
   "--color=pointer:red,marker:green,prompt:blue,border:8"])

(def ^:private preview-window
  "--preview-window=right,50%,border-left,wrap")

(def ^:private multi-args
  ["--bind=ctrl-a:select-all" "--header=TAB selects multiple entries, CTRL-A selects all"])

(defn- finder-for
  "The briko.finder Finder a pick uses: fzf with gumshoe's style (with the
   preview window when there is a preview, and the select-all binding for a
   pick of several), else sk, else the numbered list asked through the bound
   console. Programs run through gumshoe.shell/child-runner, so they get
   the environment of every other child."
  [{:keys [preview]} multi?]
  (if-let [fzf (fs/which "fzf")]
    (finder/program (str fzf) :fzf {:runner (shell/child-runner)
                                    :extra-args (cond-> style
                                                  (not-empty preview) (conj preview-window)
                                                  multi? (into multi-args))})
    (if-let [sk (fs/which "sk")]
      (finder/program (str sk) :sk {:runner (shell/child-runner)})
      (finder/numbered (console/options)))))

(defn pick-options
  "The briko.finder options of a pick from a prompt and gumshoe's options
   map. :auto-select? (true by default) lets a lone match resolve without a
   keypress; a caller resolving a resource name for a change turns it off,
   so a seeded query never auto-accepts a fuzzy match. :preview is a command
   fzf runs for the highlighted row ({} is the candidate)."
  [prompt {:keys [query auto-select? preview] :or {auto-select? true}}]
  (cond-> {:prompt (str prompt " ▶")
           :auto-select? (boolean auto-select?)
           :terminal (stdout/terminal)
           :when-unknown :console}
    (not-empty query) (assoc :query query)
    (not-empty preview) (assoc :preview preview)))

(defn- lone-match
  "The one candidate fzf's --filter finds for query, or nil when fzf is not
   installed or finds none or several. fzf answers --filter without a
   terminal, so an unattended run that names a single book still runs it,
   as fzf's --select-1 did."
  [candidates query]
  (when-let [fzf (fs/which "fzf")]
    (let [rows (mapv #(finder/row str %) candidates)
          positions (finder/choose (finder/program (str fzf) :fzf {:runner (shell/child-runner)
                                                                  :extra-args [(str "--filter=" query)]})
                                   rows {:multi? true})]
      (when (= 1 (count positions))
        (nth candidates (first positions))))))

(defn- pick-with
  "Calls (pick candidates opts) with finder. With nobody at a terminal, a
   single pick that may auto-select and has a query takes the lone match
   fzf's filter finds; anything else chooses nothing, with a warning."
  [pick finder prompt candidates opts]
  (try
    (pick candidates (assoc opts :finder finder))
    (catch clojure.lang.ExceptionInfo e
      (if (= ::finder/unattended (:type (ex-data e)))
        (or (when (and (= pick finder/pick-one) (:auto-select? opts) (seq (:query opts)))
              (lone-match (vec candidates) (:query opts)))
            (do (stdout/warn (format "no terminal to choose %s at - pass it as a flag" prompt))
                nil))
        (throw e)))))

(defn backend-options
  "Pure: the options map a UI backend declaring :select-options? receives
   from gumshoe's options: :auto-select? a boolean, true unless set false,
   and a blank :query or :preview read as nil."
  [{:keys [query auto-select? preview] :or {auto-select? true}}]
  {:query (some-> query str not-empty)
   :auto-select? (boolean auto-select?)
   :preview (some-> preview str not-empty)})

(defn select-route
  "Pure: who answers a single pick. :built-in when no backend overrides
   :select-one; :backend-options when the backend declares :select-options?
   and so takes the options map; :backend-query when it does not and the pick
   may auto-select, so it keeps its (prompt values query) call; :built-in
   again when it does not declare and the pick must not auto-select, since
   such a backend may return a lone value nobody chose."
  [{:keys [backend? select-options? auto-select?]}]
  (cond
    (not backend?) :built-in
    (true? select-options?) :backend-options
    (not (false? auto-select?)) :backend-query
    :else :built-in))

(defn select-single
  "Picks one value. The third argument may be a query string (prefills the
   filter) or an options map for more control:
     {:query        seed the filter with what the operator already typed
      :auto-select? (default true) let a lone match resolve without a keypress;
                    false when a mistyped name must never resolve silently
      :preview      an fzf preview command ({} = the highlighted candidate),
                    e.g. \"kubectl describe node {}\" - a side-pane glance}
   A UI backend declaring :select-options? receives the options map (see
   backend-options); one that does not receives only the query, and is
   bypassed for the built-in finder, with a warning, when :auto-select? is
   false. Returns nil when nothing was picked."
  ([prompt values] (select-single prompt values {}))
  ([prompt values query-or-opts]
   (let [{:keys [query] :as opts} (if (map? query-or-opts)
                                    query-or-opts
                                    {:query query-or-opts})
         pick (ui/backend :select-one)
         built-in #(pick-with finder/pick-one (finder-for opts false) prompt values (pick-options prompt opts))]
     (case (select-route {:backend? (some? pick)
                          :select-options? (ui/backend :select-options?)
                          :auto-select? (:auto-select? opts true)})
       :backend-options (pick prompt values (backend-options opts))
       :backend-query (pick prompt values query)
       :built-in (do (when pick
                       (stdout/warn (format "the UI backend does not declare :select-options?, so the built-in picker asks for %s" prompt)))
                     (built-in)))))

  ([prompt values query auto-select?]
   (select-single prompt values {:query query :auto-select? auto-select?})))

(defn select-multi
  "Picks any number of values; TAB marks several in fzf. Returns nil when
   nothing was picked."
  [prompt values]
  (if-let [pick (ui/backend :select-multi)]
    (pick prompt values)
    (not-empty (pick-with finder/pick-many (finder-for {} true) prompt values
                          (pick-options prompt {:auto-select? true})))))
