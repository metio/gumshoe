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

(def ^:private hidden-class
  "The code points briko.text/hidden-pattern names, as the inside of a regex
   character class, for the EDN escaper below, which briko does not provide.
   JSON and EDN reports therefore escape the same characters, and a regex is
   matched natively, so a large report is scanned in one pass of the JVM's
   own code."
  (let [class (.pattern text/hidden-pattern)]
    (subs class 1 (dec (count class)))))

(def ^:private hidden-pattern
  "One hidden code point (see hidden-class)."
  text/hidden-pattern)

(def ^:private hidden-in-text
  "A hidden code point other than tab, newline and carriage return: the
   whitespace JSON and EDN read between values, and which their printers
   already escape inside a string."
  (re-pattern (str "[" hidden-class "&&[^\\t\\n\\r]]")))

(defn- unicode-escape
  "The \\uXXXX escape of the code points in s, a surrogate pair for one above
   U+FFFF. JSON and EDN strings both read it back as the same characters."
  [^String s]
  (apply str (map #(format "\\u%04X" (int %)) s)))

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

(def ^:private edn-token
  "A string literal, a character literal or a hidden code point of EDN text.
   The string's loop is unrolled with possessive quantifiers, so a long string
   neither backtracks nor deepens the regex engine's stack."
  (re-pattern (str "\"[^\"\\\\]*+(?:\\\\[\\s\\S][^\"\\\\]*+)*+\""
                   "|\\\\([\\s\\S])"
                   "|" hidden-in-text)))

(defn- edn-escaped
  "printed, a text pr-str produced, with every hidden code point in a string
   literal written as \\uXXXX, and a character literal of a hidden character
   as \\uXXXX. One anywhere else, which edn-name-safe keeps from occurring, is
   escaped the same way, so none is ever written raw."
  [^String printed]
  (str/replace printed edn-token
               (fn [[token literal]]
                 (cond
                   (str/starts-with? token "\"")
                   (if (re-find hidden-pattern token)
                     (str/replace token hidden-pattern unicode-escape)
                     token)
                   literal (if (re-find hidden-pattern literal)
                             (unicode-escape literal)
                             token)
                   :else (unicode-escape token)))))

(def edn-readers
  "The reader functions for the tags edn-text writes a keyword or symbol
   holding a hidden code point under, for clojure.edn/read's :readers, so a
   reader gets back the keyword or symbol that was printed."
  {'gumshoe/keyword keyword
   'gumshoe/symbol symbol})

(defn- edn-name-safe
  "data with every keyword and symbol whose text holds a hidden code point
   replaced by a gumshoe/keyword or gumshoe/symbol tagged literal over that
   text, because EDN has no escape inside a keyword or symbol. Records stay
   records."
  [data]
  (letfn [(named [v]
            (cond
              (not (re-find hidden-pattern (str v))) v
              (keyword? v) (tagged-literal 'gumshoe/keyword (subs (str v) 1))
              :else (tagged-literal 'gumshoe/symbol (str v))))
          (walk [v]
            (cond
              (or (keyword? v) (symbol? v)) (named v)
              (not (coll? v)) v
              (map? v) (let [entry (fn [[k mv]] [(walk k) (walk mv)])]
                         (if (record? v)
                           (reduce (fn [m [ok :as e]]
                                     (let [[mk mv] (entry e)]
                                       (assoc (if (= ok mk) m (dissoc m ok)) mk mv)))
                                   v v)
                           (refill v {} (map entry))))
              (vector? v) (mapv walk v)
              (set? v) (refill v #{} (map walk))
              :else (doall (map walk v))))
          ;; a sorted collection cannot compare a tagged literal with the
          ;; keywords beside it, so it becomes an unsorted one
          (refill [v unsorted xf]
            (try (into (empty v) xf v)
                 (catch ClassCastException _ (into unsorted xf v))))]
    (walk data)))

(defn edn-text
  "data printed as EDN, as pr-str prints it, with every hidden code point (see
   briko.text/hidden?) in a string or character literal written as \\uXXXX, so clojure.edn
   reads back exactly the strings and characters that were printed. A keyword
   or symbol holding a hidden code point is printed as #gumshoe/keyword or
   #gumshoe/symbol over its text, since EDN cannot escape one; edn-readers reads
   those back. Data without a hidden code point prints exactly as pr-str prints
   it."
  [data]
  (try
    (briko-edn/write-string data)
    (catch clojure.lang.ExceptionInfo e
      (when-not (briko-edn/refusal? e) (throw e))
      (let [printed (pr-str data)]
        (if (re-find hidden-in-text printed)
          (edn-escaped (pr-str (edn-name-safe data)))
          printed)))))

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
