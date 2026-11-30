;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns gumshoe.stdout
  "The output primitives every book composes its terminal output from.

   Diagnostics (sections, report lines, task lists, banners, commands) go to
   stderr; results go to stdout. That keeps `bb <book> --output json | jq`
   and `> result.txt` clean while the interactive chatter stays visible on
   the terminal.

   The surface, each taking its marks from the active theme (gumshoe.theme):

     (print-section \"Title\")            a titled rule
     (line :success \"text\")             a report line for any outcome:
                                         :success :failure :finding :info
                                         :done :not-yet :in-progress :skipped
     (item :not-yet \"text\")             the same, one level in
     (note \"text\") (detail \"text\")     a plain line, at the margin or one in
     (banner :failure \"text\")           a full-width banner
     (print-table cols rows)             an aligned table
     (print-command \"kubectl\" ...)       the echo of a command about to run
     gumshoe.progress/run-steps          a live task list of a book's own steps

   ok, error, warn, check-ok and check-error are the names lines had before
   outcomes were named; each prints the same as its `line`/`item` outcome.
   The strings these print are rendered by gumshoe.render, pure functions
   of a context, which `context` builds from the active theme and terminal."
  (:require [briko.paths :as paths]
            [briko.terminal :as terminal]
            [briko.text :as text]
            [clojure.string :as str]
            [gumshoe.render :as render]
            [gumshoe.theme :as theme]))

(def fixed-width
  "The width of output that is captured: piped, redirected or recorded output
   is compared and shared, so it must not depend on the terminal it came from."
  80)

(def ^:private width-range
  "The narrowest and widest width a live terminal or GUMSHOE_WIDTH gives
   rules, banners and wrapped prose."
  [60 120])

(defn- parse-width
  "The width the text value names, a whole number of at most
   briko.terminal/max-columns, or nil."
  [value]
  (when-let [digits (some-> value str str/trim not-empty (#(re-matches #"\d{1,5}" %)))]
    (let [n (parse-long digits)]
      (when (<= n terminal/max-columns) n))))

(defn choose-width
  "Pure: the output width from what is known about the destination. :override
   is the width GUMSHOE_WIDTH names and wins wherever output goes; :live? says
   the destination is a terminal, whose :columns (briko.terminal/width over
   COLUMNS and the terminal's size, nil when unknown) are used; anything else,
   and a terminal whose size is unknown, gets the fixed width. A width from
   either source is clamped to 60-120, so a very wide terminal does not
   stretch a rule across the screen and a narrow one keeps titles readable."
  [{:keys [override live? columns]}]
  (let [[low high] width-range
        clamp #(max low (min high %))]
    (cond
      override (clamp override)
      (and live? columns) (clamp columns)
      :else fixed-width)))

(defn observe
  "The output decisions of a run, read from terminal, a
   briko.terminal/Terminal: :color?, whether stdout gets colour
   (briko.terminal/color?: FORCE_COLOR, NO_COLOR, TERM=dumb, then whether
   stdout is a terminal); :stderr-terminal? and :stdout-terminal?; :no-color?, whether NO_COLOR is
   set and not empty; and three widths, each read only when first needed: :width, the
   width of rules and banners on stderr; :results-width, the width results
   on stdout wrap at (nil unless stdout is a terminal or GUMSHOE_WIDTH is
   set, so captured results keep one line per hint); :terminal-columns, the
   unclamped columns a line repainted on stderr must fit (nil when
   unknown). :terminal is the terminal itself, and :no-color-flag the atom
   disable-colors! sets for this run."
  [terminal]
  (let [opts {:terminal terminal}
        override (parse-width (terminal/env terminal "GUMSHOE_WIDTH"))
        stderr? (terminal/terminal? :stderr opts)
        stdout? (terminal/terminal? :stdout opts)
        live (delay (terminal/width {:terminal terminal :env ["COLUMNS"] :fallback nil}))]
    {:terminal terminal
     :no-color-flag (atom false)
     :color? (terminal/color? :stdout opts)
     :no-color? (not (contains? #{nil ""} (terminal/env terminal "NO_COLOR")))
     :stderr-terminal? stderr?
     :stdout-terminal? stdout?
     :width (delay (choose-width {:override override :live? stderr? :columns (when stderr? @live)}))
     :results-width (delay (when (or override stdout?)
                             (choose-width {:override override :live? stdout? :columns (when stdout? @live)})))
     :terminal-columns (delay (when stderr? (or (when (and override (pos? override)) override) @live)))}))

(def ^:dynamic *output*
  "The output decisions of the current run (see observe), bound by
   with-run-terminal where a book or a door starts, so the terminal is read
   once per run and --no-color lasts as long as the run. Unbound, every
   decision reads briko.terminal/system afresh. Tests bind a
   briko.terminal.fake terminal with with-terminal."
  nil)

(defmacro with-terminal
  "Evaluates body with every output decision read from terminal, a
   briko.terminal/Terminal, once (see observe), and --no-color unset."
  [terminal & body]
  `(binding [*output* (observe ~terminal)] ~@body))

(defn call-with-run-terminal
  "Calls f with the output decisions of the run: those already bound, so a
   book started inside a door shares the door's, else ones read from
   briko.terminal/system."
  [f]
  (if *output*
    (f)
    (binding [*output* (observe terminal/system)] (f))))

(defmacro with-run-terminal
  "Evaluates body with the output decisions of the run (see
   call-with-run-terminal)."
  [& body]
  `(call-with-run-terminal (fn [] ~@body)))

(defn- output
  "The output decisions in effect: the bound ones, else those of
   briko.terminal/system read now."
  []
  (or *output* (observe terminal/system)))

(def ^:dynamic *width*
  "The diagnostics width, when bound; tests and callers that render for a
   known destination bind it."
  nil)

(def unknown-terminal-columns
  "The columns a repainted line keeps to when the terminal's are unknown:
   narrow enough for any terminal still in use."
  40)

(defn terminal-columns
  "The columns a line repainted in place on stderr must fit: *width* when
   bound, else the terminal's own (GUMSHOE_WIDTH, COLUMNS, then its size,
   unclamped, because a repainted line must fit the real terminal), else
   unknown-terminal-columns."
  []
  (or *width* @(:terminal-columns (output)) unknown-terminal-columns))

(defn width
  "The width rules, banners and wrapped prose on stderr fill."
  []
  (or *width* @(:width (output))))

(defn results-wrap-width
  "The width to wrap results on stdout at, or nil to leave them unwrapped."
  []
  (or *width* @(:results-width (output))))

(def ^:private unbound-no-color-flag
  "Whether --no-color was passed to code running outside any run (see
   *output*)."
  (atom false))

(defn- no-color-flag
  "The atom holding whether the operator passed --no-color: the run's, else
   unbound-no-color-flag. It is kept apart from the colour decision, which is
   also off when stdout is merely captured: a captured stdout says nothing
   about the terminal on stderr, the flag says no decoration at all."
  []
  (if *output* (:no-color-flag *output*) unbound-no-color-flag))

(defn disable-colors!
  "Turns off ANSI coloring for the rest of the run (the --no-color flag)."
  []
  (reset! (no-color-flag) true))

(defn colors-enabled?
  "Whether this run writes ANSI colour: the terminal allows it (see observe)
   and --no-color was not passed."
  []
  (boolean (and (not @(no-color-flag)) (:color? (output)))))

(defn no-color-requested?
  "Whether the operator asked for no colour with --no-color this run."
  []
  @(no-color-flag))

(defn terminal
  "The briko.terminal/Terminal output decisions are read from: the one
   with-terminal bound, else briko.terminal/system."
  []
  (:terminal (output)))

(defn attended?
  "Whether an operator is at the terminal to answer a question or drive a
   picker: stdin and stderr are both terminals (briko.terminal/attended?
   over `terminal`). Where their kind cannot be told, as without /proc, the
   runtime's console decides, so an operator on macOS is still asked."
  []
  (terminal/attended? {:terminal (terminal) :when-unknown :console}))

(defn stdout-terminal?
  "Whether stdout is a terminal this run."
  []
  (:stdout-terminal? (output)))

(defn context
  "The render context of this run: the active theme, and whether colour is on
   - both a colour-capable destination (tty, FORCE_COLOR, no NO_COLOR or
   --no-color) and a theme that permits it. `width` adds the column budget a
   rule or banner fills."
  ([] {:theme (theme/active-theme)
       :color? (boolean (and (colors-enabled?) (theme/token :color? true)))})
  ([width] (assoc (context) :width width)))

(defn hanging
  "text after a label, wrapped to at columns with every further line indented
   under the text, or the plain line when at is nil."
  [indent label text at]
  (let [lead (str indent label)]
    (if-not at
      (str lead text)
      (let [pad (apply str (repeat (text/columns lead) \space))
            [first-line & more] (text/wrap text (max 20 (- at (text/columns lead))))]
        (str/join "\n" (cons (str lead first-line) (map #(str pad %) more)))))))

(defn shorten-path
  "Replaces the home-directory prefix of a path with ~, so a long absolute path
   reads shorter while staying copy-pasteable. A path outside home is unchanged.
   The home is the one a shell expands ~ to, $HOME, then the user.home
   property, matched on a path boundary only (briko.paths/abbreviate-home)."
  [path]
  (paths/abbreviate-home (str path)))

;; Colour needs both a colour-capable destination (tty / FORCE_COLOR / not
;; NO_COLOR) and a theme that permits it, so a :plain theme is always colourless.
(defn red "text in red when colour is on." [text] (render/paint (context) :red text))
(defn green "text in green when colour is on." [text] (render/paint (context) :green text))
(defn yellow "text in yellow when colour is on." [text] (render/paint (context) :yellow text))
(defn blue "text in blue when colour is on." [text] (render/paint (context) :blue text))
(defn bold "text in bold when colour is on." [text] (render/paint (context) :bold text))

(defn err-println
  "Prints to stderr - the channel for everything that is not a result."
  [& parts]
  (binding [*out* *err*]
    (apply println parts)))

(defn animate?
  "Pure: whether a line on stderr may be repainted in place. The repaint
   writes carriage returns to stderr, so stderr must be a terminal: `bb book
   2> run.log` gets the line once instead of a frame every 90 ms, and
   FORCE_COLOR asks for colour, not for cursor movement into a log. NO_COLOR
   and --no-color turn it off as well. Whether stdout is captured plays no
   part, so `-o json | jq` keeps the live line on the terminal."
  [{:keys [stderr-terminal? no-color? no-color-flag?]}]
  (boolean (and stderr-terminal?
                (not no-color?)
                (not no-color-flag?))))

(def ^:dynamic *in-task-list*
  "True while a gumshoe.progress task list collects what its steps print. A
   spinner writing carriage returns there would land in a step's text, so
   with-spinner prints its message once instead."
  false)

(defn stderr-animates?
  "Whether a line on stderr may be repainted in place this run (see
   animate?), from the output decisions in effect."
  []
  (let [{:keys [stderr-terminal? no-color?]} (output)]
    (animate? {:stderr-terminal? stderr-terminal?
               :no-color? no-color?
               :no-color-flag? (no-color-requested?)})))

(defn- stderr-live?
  "Whether with-spinner animates: stderr may be repainted (see
   stderr-animates?) and no task list collects what is printed."
  []
  (and (not *in-task-list*) (stderr-animates?)))

(defn with-spinner
  "Runs thunk while animating a spinner with the message on stderr, so a slow
   fetch never looks like a hang. Returns thunk's value. Only animates when
   stderr is a live terminal (animate?); elsewhere it prints the message once
   and runs. The spinner writes to stderr only and erases its own line when
   done, so a captured result and a scrolling log both stay clean."
  [message thunk]
  (if (stderr-live?)
    (let [ctx (context)
          running (atom true)
          animation (future
                      (loop [i 0]
                        (when @running
                          (binding [*out* *err*]
                            (print (str "\r" (render/spinner-frame ctx i) " " message))
                            (flush))
                          (Thread/sleep 90)
                          (recur (inc i)))))]
      (try
        (thunk)
        (finally
          (reset! running false)
          @animation
          (binding [*out* *err*]
            (print (str "\r" (apply str (repeat (+ 4 (count message)) \space)) "\r"))
            (flush)))))
    (do (err-println message)
        (thunk))))

(defn print-section-marker
  "A full-width rule with no title, closing a block of output."
  []
  (err-println (render/rule (context (width)))))

(defn print-section
  "A titled horizontal rule: ── Title ─────────. A title too long for the frame is
   elided in the middle, so the rule always closes within the width."
  [title]
  (err-println (render/section (context (width)) title)))

(defn print-banner
  "A full-width banner that is hard to miss, every line passed through color-fn
   (red, green, yellow ...). `banner` takes the colour and the leading glyph
   from an outcome instead."
  [color-fn text]
  (let [line (render/rule (context (width)))]
    (err-println (color-fn line))
    (err-println (color-fn (str "  " text)))
    (err-println (color-fn line))))

(defn banner
  "A full-width banner for an outcome: the theme's mark and colour for it, and
   the text."
  [outcome text]
  (doseq [l (render/banner (context (width)) outcome text)]
    (err-println l)))

(defn line
  "A report line on stderr: the theme's mark for outcome, then the parts joined
   by spaces. The outcomes are those gumshoe.theme/outcomes names - :success,
   :failure, :finding and :info for what a check concluded, :done, :not-yet,
   :in-progress and :skipped for how far a piece of work got."
  [outcome & parts]
  (err-println (render/line (context) outcome (str/join " " parts))))

(defn item
  "A report line one level in (see line): one check of a list under a section
   or a top-level line."
  [outcome & parts]
  (err-println (render/item (context) outcome (str/join " " parts))))

(defn note
  "A plain line on stderr with no mark, the parts joined by spaces: prose a
   book explains itself with, a blank line, a hint. err-println, under the
   name the surface documents."
  [& parts]
  (err-println (str/join " " parts)))

(defn detail
  "A plain line one level in, with no mark: the explanation under an item, a
   command to run by hand, a row of a hand-laid list."
  [& parts]
  (err-println (render/detail (context) (str/join " " parts))))

(defn child-warnings
  "Prints the warnings a step's child commands wrote under the step's line
   (render/warning-lines); nothing when there are none."
  [warnings]
  (run! err-println (render/warning-lines (context) warnings)))

(defn ok
  "A success line: (line :success ...)."
  [& parts]
  (apply line :success parts))

(defn error
  "A failure line: (line :failure ...)."
  [& parts]
  (apply line :failure parts))

(defn warn
  "A finding line, something worth the operator's attention: (line :finding ...)."
  [& parts]
  (apply line :finding parts))

(defn check-ok
  "A passed check one level in: (item :success ...)."
  [& parts]
  (apply item :success parts))

(defn check-error
  "A failed check one level in: (item :failure ...)."
  [& parts]
  (apply item :failure parts))

(defn selected
  "Echoes a resolved selection - the label and what was chosen - to the terminal.
   An interactive fuzzy pick otherwise leaves no trace in the run's visible output,
   only in the recording's selections.edn, so a copy-pasted transcript cannot show
   which subject the run acted on. Diagnostic, so it joins the other chatter on
   stderr; a multi-pick collection is rendered comma-separated."
  [label value]
  (err-println (render/mark (context) :info)
               (str (bold label) ":")
               (green (if (coll? value) (str/join ", " value) (str value)))))

(defn data-table
  "Formats key/value data as aligned lines, preserving insertion order."
  [data]
  (if (empty? data)
    ""
    (let [labels (map name (keys data))
          label-width (apply max (map count labels))]
      (->> (map (fn [label value] (format (str "%-" label-width "s : %s") label value))
                labels
                (vals data))
           (str/join "\n")))))

(defn print-data-table
  "Prints key/value data (see data-table) under a rule."
  [data]
  (print-section-marker)
  (err-println (data-table data)))

(defn table
  "Renders rows as an aligned text table (briko.text/table): `columns` is a
   seq of [header accessor] pairs, accessor a keyword or a fn of the row.
   Each column is padded to its widest cell in terminal columns, colour codes
   excluded, and trailing padding is trimmed. Returns the table as a string,
   header line first; empty rows yield an empty string."
  [columns rows]
  (str/join "\n" (text/table columns rows)))

(defn print-table
  "Prints a titled table: the header row in bold, then each data row. A table with
   no rows prints nothing, so a caller need not guard the empty case."
  [columns rows]
  (when (seq rows)
    (let [[header & body] (str/split-lines (table columns rows))]
      (err-println (bold header))
      (doseq [line body] (err-println line)))))

(defn print-command
  "Shows the exact command about to run, so the underlying tooling stays learnable."
  [& args]
  (err-println (render/command (context) args)))
