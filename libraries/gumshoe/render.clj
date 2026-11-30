;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns gumshoe.render
  "The pure half of gumshoe's output: every function here takes a render
   context and returns the string a book prints, so a test renders under any
   theme and colour setting without touching a stream. gumshoe.stdout builds
   the context from the active theme and the terminal and does the printing.

   A context is a map

     {:theme  a resolved theme (gumshoe.theme/resolve-theme)
      :color? whether ANSI colour may be written
      :width  the column budget of a rule, when one is drawn}

   With :color? false an outcome is drawn with its :plain glyph where the
   theme gives one, so a theme whose glyphs differ only by colour still tells
   success from failure in a log file."
  (:require [briko.edn :as briko-edn]
            [briko.json :as briko-json]
            [briko.text :as text]
            [clojure.string :as str]
            [clojure.walk :as walk]
            [gumshoe.theme :as theme]))

(def ^:private sgr
  "The SGR parameters of each colour gumshoe.theme/colors names."
  {:red "31" :green "32" :yellow "33" :blue "34" :bold "1" :dim "2"})

(defn context
  "A render context for a theme and a colour setting. The theme is a map,
   resolved or partial, or the name of a registered theme; an unknown name
   gives the default."
  ([theme color?] (context theme color? nil))
  ([theme color? width]
   (let [resolved (if (keyword? theme)
                    (or (theme/named theme) (theme/resolve-theme nil))
                    (theme/resolve-theme theme))]
     {:theme resolved
      :color? (boolean (and color? (:color? resolved true)))
      :width width})))

(defn paint
  "text wrapped in the escape of `color` (one of gumshoe.theme/colors) when
   the context allows colour, else text unchanged. An unknown or nil colour
   leaves the text as it is."
  [{:keys [color?]} color text]
  (let [code (get sgr color)]
    (if (and color? code) (text/paint text code) (str text))))

(defn mark
  "The glyph of an outcome, coloured as the theme says; with colour off, its
   :plain fallback when the theme gives one."
  [{:keys [theme color?] :as ctx} outcome]
  (let [{:keys [glyph color plain]} (theme/outcome-in theme outcome)]
    (if color?
      (paint ctx color glyph)
      (or plain glyph))))

(defn line
  "A report line: the outcome's mark, then the text."
  [ctx outcome text]
  (str (mark ctx outcome) " " text))

(defn item
  "A report line one level in, under a heading or a top-level line - the shape
   of each check in a list of checks."
  [ctx outcome text]
  (str "  " (line ctx outcome text)))

(defn detail
  "A plain line one level in, with no mark: the explanation under an item, a
   command to run by hand, a row of a hand-laid list."
  [_ctx text]
  (str "  " text))

(defn warning-lines
  "The lines showing the warnings a step's child commands wrote, two levels
   in under the step's own line, each marked as a finding."
  [ctx warnings]
  (mapv #(detail ctx (item ctx :finding %)) warnings))

(defn rule
  "A full-width horizontal rule."
  [{:keys [theme width]}]
  (apply str (repeat width (:rule theme))))

(defn section
  "A titled horizontal rule: ── Title ─────────. A title too long for the frame is
   elided in the middle, so the rule always closes within the width."
  [{:keys [theme width] :as ctx} title]
  (let [title (text/elide title (max 0 (- width 6)))
        rule (:rule theme)
        padding (apply str (repeat (max 0 (- width 4 (text/columns title))) rule))]
    (str rule rule " " (paint ctx :bold title) " " padding)))

(defn banner
  "A full-width banner that is hard to miss: a rule, the outcome's mark and the
   text, and a rule, each line in the outcome's colour. Returns the three lines."
  [{:keys [theme] :as ctx} outcome text]
  (let [{:keys [color]} (theme/outcome-in theme outcome)
        edge (rule ctx)]
    [(paint ctx color edge)
     (paint ctx color (str "  " (mark (assoc ctx :color? false) outcome) " " text))
     (paint ctx color edge)]))

(defn spinner-frame
  "Frame n of the theme's spinner, in the in-progress colour."
  [{:keys [theme] :as ctx} n]
  (let [frames (:spinner theme)]
    (paint ctx (:color (theme/outcome-in theme :in-progress)) (nth frames (mod n (count frames))))))

(def task-outcomes
  "The outcome a live task list draws for each state of a task. A running task
   draws a spinner frame instead while the list repaints in place. An :unread
   task could not learn its answer and draws :not-yet, so it never reads as
   done; a :warned one finished with a caveat and draws :finding."
  {:pending :not-yet
   :running :in-progress
   :done :done
   :failed :failure
   :unread :not-yet
   :warned :finding
   :skipped :skipped})

(defn task
  "One row of a live task list: the mark of the task's state, then its label.
   With a frame, a running task draws that spinner frame; without one, the
   in-progress mark."
  ([ctx status label] (task ctx status label nil))
  ([ctx status label frame]
   (str "  "
        (if (and (= :running status) frame)
          (spinner-frame ctx frame)
          (mark ctx (get task-outcomes status :not-yet)))
        " " label)))

(defn step-lines
  "The lines of one row of a task list, as the list draws it: the task line,
   then, one level further in, the reason it did not finish, the text its
   work printed and, while it runs, its latest status note. A row is

     {:label \"…\" :status :pending|:running|:done|:failed|:unread|:warned|:skipped
      :reason \"…\" :output \"text the step printed\" :note \"…\"}

   Options: :frame draws a running task's spinner frame, :tail keeps only the
   last n lines of the output, and :width cuts every line to that many
   columns (a repainted list must not wrap, or the repaint loses count)."
  ([ctx row] (step-lines ctx row {}))
  ([ctx {:keys [label status reason output note]} {:keys [frame tail width]}]
   (let [printed (when-not (str/blank? output) (str/split-lines (str/trimr output)))
         printed (if (and tail (> (count printed) tail)) (take-last tail printed) printed)]
     (mapv #(if width (text/elide % width) %)
           (concat [(task ctx status label frame)]
                   (when-not (str/blank? reason) [(str "    " reason)])
                   (map #(str "    " %) printed)
                   (when (and (= :running status) (not (str/blank? note)))
                     [(str "    " (paint ctx :dim note))]))))))

(defn json-escaped
  "printed, a text cheshire (or any JSON writer) produced, with every hidden
   code point (see briko.text/hidden?) written as \\uXXXX. Outside strings a JSON writer
   puts nothing but ASCII and whitespace, and inside them it already escapes
   tab, newline and carriage return, so every other hidden code point sits in
   a string, where the escape reads back as the same character. Other
   non-ASCII text, such as Größe or 日本, stays readable
   (briko.json/escape-hidden)."
  [printed]
  (briko-json/escape-hidden printed))

(def edn-name-tags
  "The tags an EDN report writes a keyword or symbol under when it would not
   read back as itself - one holding a hidden code point or whitespace, say -
   since EDN has no escape inside a name. The value under the tag is the
   name's text as a string."
  {:keyword 'gumshoe/keyword :symbol 'gumshoe/symbol})

(def edn-readers
  "The reader functions for the tags of edn-name-tags, for clojure.edn/read's
   or briko.edn/read-string's :readers, so a reader gets back the keyword or
   symbol that was printed."
  (briko-edn/name-readers edn-name-tags))

(def ^:private edn-options
  "How edn-text and edn-pretty write: a record as the map of its fields, a
   ratio as a ratio literal, and an unreadable name under edn-name-tags."
  {:records :as-maps :ratios? true :name-tags edn-name-tags})

(defn- plain-name
  "A keyword or symbol that briko.edn can write under edn-name-tags, or its
   text when no tag rebuilds it exactly (a namespace holding a slash, an
   empty name)."
  [v]
  (let [ns-part (namespace v)]
    (if (or (str/blank? (name v)) (and ns-part (or (str/blank? ns-part) (str/includes? ns-part "/"))))
      (str v)
      v)))

(defn- plain-leaf
  "An EDN-representable stand-in for the leaf v: a java.time.Instant as the
   java.util.Date of the same moment, a float as a double, a name no tag
   rebuilds as its text, and any other value EDN has no literal for as its
   string form."
  [v]
  (cond
    (or (nil? v) (string? v) (boolean? v) (char? v) (uuid? v)
        (instance? java.util.Date v) (ratio? v)
        (instance? Long v) (instance? Integer v) (instance? Short v) (instance? Byte v)
        (instance? Double v) (instance? BigDecimal v) (instance? BigInteger v)
        (instance? clojure.lang.BigInt v)) v
    (instance? Float v) (double v)
    (instance? java.time.Instant v) (java.util.Date/from v)
    (or (keyword? v) (symbol? v)) (plain-name v)
    :else (str v)))

(defn- edn-plain
  "data with every value EDN cannot represent replaced by plain-leaf's
   stand-in and every record by a plain map, so one exotic field in a
   finding or a book's :extra does not cost the whole report."
  [data]
  (walk/postwalk (fn [v]
                   (cond
                     (record? v) (into {} v)
                     (or (coll? v) (map-entry? v)) v
                     :else (plain-leaf v)))
                 data))

(defn- edn-write
  "data written by write (briko.edn/write-string or write-pretty) with
   opts over edn-options. A value EDN has no literal for is written as
   edn-plain's stand-in instead of failing the whole text."
  [write data opts]
  (let [opts (merge edn-options opts)]
    (try
      (write data opts)
      (catch clojure.lang.ExceptionInfo e
        (if (contains? #{:briko.edn/not-edn :briko.edn/unreadable-name} (:type (ex-data e)))
          (write (edn-plain data) opts)
          (throw e))))))

(defn edn-text
  "data written as EDN on one line by briko.edn/write-string, laid out as
   pr-str lays it out, with every hidden code point (see briko.text/hidden?)
   in a string or character written as \\uXXXX, so clojure.edn reads back
   exactly the strings and characters that were written. A keyword or
   symbol that would not read back as itself is written under
   edn-name-tags, which edn-readers reads back; a record is written as the
   map of its fields. A value EDN has no literal for - a java.time value
   other than an Instant, a float, any other object - is written as its
   string form (an Instant as an #inst, a float as a double), so the text
   never holds anything clojure.edn cannot read."
  [data]
  (edn-write briko-edn/write-string data nil))

(defn edn-pretty
  "data written as edn-text writes it, laid out over lines of at most 72
   columns by briko.edn/write-pretty, ending in a newline: for EDN files
   a person reads, such as a run's recording."
  [data]
  (edn-write briko-edn/write-pretty data {:width 72}))

(defn live-line
  "The one line a live task list repaints, from the rows it has not printed
   for good yet: a spinner frame, then what is in flight. The first running
   row with a status note (gumshoe.progress/status!) shows as its label and
   that note, with how many more run; else one running row shows its label
   and several their count and labels; with nothing running, how many rows
   have not started. Nil when there is nothing in flight. The text is cut at
   the end to `width` columns, so the line never wraps; nil leaves it whole."
  [ctx rows {:keys [frame width]}]
  (let [running (filter #(= :running (:status %)) rows)
        noted (first (remove #(str/blank? (:note %)) running))
        waiting (count (filter #(= :pending (:status %)) rows))
        text (cond
               noted (str (text/printable (:label noted)) ": " (text/printable (:note noted))
                          (when (next running) (str " (" (dec (count running)) " more running)")))
               (= 1 (count running)) (text/printable (:label (first running)))
               (seq running) (str (count running) " running: "
                                  (str/join ", " (map (comp text/printable :label) running)))
               (pos? waiting) (str waiting " not started"))]
    (when text
      (let [spinner (spinner-frame ctx (or frame 0))
            lead (str "  " (text/strip-escapes spinner) " ")
            body (if width (text/cut text (max 0 (- width (text/columns lead)))) text)]
        (str "  " spinner " " (if noted (paint ctx :dim body) body))))))

(defn command
  "The echo of a command about to run: $ and the words."
  [ctx words]
  (str (paint ctx :blue "$") " " (str/join " " words)))
