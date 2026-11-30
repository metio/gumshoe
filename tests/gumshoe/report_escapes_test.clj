;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns gumshoe.report-escapes-test
  "json and edn reports write every hidden code point (control, format,
   separator, lone surrogate, unassigned, default-ignorable) as \\uXXXX, in a
   book's :extra as much as anywhere, so evidence reaches a reader whole and
   nothing in it reaches a terminal or an agent raw."
  (:require [briko.json :as briko-json]
            [briko.text :as text]
            [clojure.edn :as edn]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [gumshoe.detective :as detective]
            [gumshoe.render :as render]))

(defn- quietly
  "The value of (f) with stdout and stderr captured, as [value out err]."
  [f]
  (let [out (java.io.StringWriter.)
        err (java.io.StringWriter.)
        value (binding [*out* out *err* err] (f))]
    [value (str out) (str err)]))

(defn- code-point-string
  "The string of the code points cps."
  [& cps]
  (let [sb (StringBuilder.)]
    (doseq [cp cps] (.appendCodePoint sb (int cp)))
    (str sb)))

(def ^:private hostile-parts
  "One sample of every class hidden? names: C0 (ESC with a screen clear, BEL,
   NUL), DEL, C1 (the 8-bit CSI, NEL), the bidirectional embeddings, overrides,
   isolates and marks, the Arabic letter mark, zero-width space, joiners and
   word joiner, the byte order mark, the soft hyphen, line and paragraph
   separators, a variation selector, a Hangul filler, a tag character, a lone
   high and a lone low surrogate, an unassigned code point and a noncharacter."
  ["\u001b[2J" "\u0007" "\u0000" "\u007f" "\u009b" "\u0085"
   "\u202a" "\u202b" "\u202c" "\u202d" "\u202e"
   "\u2066" "\u2067" "\u2068" "\u2069" "\u200e" "\u200f" "\u061c"
   "\u200b" "\u200c" "\u200d" "\u2060" "\ufeff" "\u00ad"
   "\u2028" "\u2029" "\ufe0f" "\u3164"
   (code-point-string 0xE0041)
   "\ud800" "\udc00" "\u0378" "\uffff"])

(def ^:private hostile
  (str "evil " (str/join "x" hostile-parts) " end"))

(def ^:private readable
  "Non-ASCII text that is not hidden and stays readable on the wire."
  "Größe 日本 café ✓")

(def ^:private extra
  "A book's :extra with hidden code points in values, nested values, string
   keys, keyword and symbol keys and a character."
  {:rows [{:name hostile :labels {hostile hostile}}
          {:name readable :note (str readable hostile)}]
   :nested {:deeper [#{hostile} (list hostile)]}
   hostile [hostile]
   (keyword (str "key " hostile)) "keyword key"
   :symbol (symbol hostile)
   :char (char 0x9b)})

(defn- raw-hidden
  "The hidden code points in printed outside the whitespace that separates
   JSON or EDN values, as hex strings."
  [^String printed]
  (->> (.toArray (.codePoints printed))
       (filter text/hidden?)
       (remove #{9 10 13})
       (map #(format "U+%04X" %))
       distinct
       vec))

(defn- report-output
  "What the report writes on stdout in format for no findings and the
   hostile extra data."
  [format]
  (second (quietly #(detective/report! [] [] format extra))))

(deftest every-sample-is-hidden
  (doseq [part hostile-parts
          :let [cps (.toArray (.codePoints ^String part))]]
    (is (some text/hidden? cps) (pr-str part)))
  (testing "readable non-ASCII text is not hidden"
    (is (not-any? text/hidden? (.toArray (.codePoints ^String readable))))))

(deftest json-report-writes-no-hidden-code-point-and-reads-back-whole
  (let [out (report-output "json")
        read (briko-json/parse-string out)]
    (is (= [] (raw-hidden out)))
    (testing "the bytes on the wire hold none either: a lone surrogate is escaped, not replaced"
      (is (= out (String. (.getBytes ^String out "UTF-8") "UTF-8"))))
    (testing "a JSON reader gets back exactly what an escaping writer would have encoded"
      (is (= (briko-json/parse-string (briko-json/write-string extra))
             (select-keys read (keys (briko-json/parse-string (briko-json/write-string extra))))))
      (is (= hostile (get-in read ["rows" 0 "name"])))
      (is (= hostile (get-in read ["rows" 0 "labels" hostile])))
      (is (= [hostile] (get read hostile)))
      (is (= "\u009b" (get read "char"))))
    (testing "readable non-ASCII text stays as it is"
      (is (str/includes? out readable)))))

(deftest edn-report-writes-no-hidden-code-point-and-reads-back-whole
  (let [out (report-output "edn")
        read (edn/read-string {:readers render/edn-readers} out)]
    (is (= [] (raw-hidden out)))
    (is (= out (String. (.getBytes ^String out "UTF-8") "UTF-8")))
    (testing "clojure.edn gets back the exact strings, keys, keywords, symbols and characters"
      (is (= extra (select-keys read (keys extra)))))
    (testing "a keyword or symbol holding a hidden code point is tagged, as EDN cannot escape one"
      (is (str/includes? out "#gumshoe/keyword \"key evil "))
      (is (str/includes? out "#gumshoe/symbol \"evil ")))
    (testing "a character is written as a \\u literal"
      (is (str/includes? out ":char \\u009B")))
    (testing "readable non-ASCII text stays as it is"
      (is (str/includes? out readable)))))

(deftest clean-data-prints-as-before
  (let [data {:findings [{:severity :info :summary readable}]
              :rows [{:name "web" :n 1 :at #inst "2026-11-28T00:00:00Z"}]
              :c \a :q "say \"hi\"\n" :s 'sym}]
    (is (= (pr-str data) (render/edn-text data)))
    (is (= (briko-json/write-string data {:pretty? true :escape-hidden? false}) (detective/json-report data)))))

(deftest a-backslash-or-quote-in-text-does-not-confuse-the-escaper
  (let [data {"a\\" "\\\u202e\"" :b "\"\\u202e\"" :c \" :d \\ :e [\u0085 "x"]}]
    (is (= (briko-json/parse-string (briko-json/write-string (dissoc data :c :d :e)))
           (briko-json/parse-string (detective/json-report (dissoc data :c :d :e))))
        "json")
    (is (= data (edn/read-string (render/edn-text data))) "edn")
    (is (= [] (raw-hidden (render/edn-text data))))
    (is (= [] (raw-hidden (detective/json-report (dissoc data :c :d :e)))))))

(deftest a-sorted-map-with-a-tagged-key-still-prints
  (let [data {:s (sorted-map :a 1 (keyword "x\u200b") 2)}
        out (render/edn-text data)]
    (is (= [] (raw-hidden out)))
    (is (= data (edn/read-string {:readers render/edn-readers} out)))))

(deftest plain-writers-fail-these-checks
  (testing "an unescaped JSON writer and pr-str write hidden code points raw, so the checks above can fail"
    (is (seq (raw-hidden (briko-json/write-string extra {:pretty? true :escape-hidden? false}))))
    (is (seq (raw-hidden (pr-str extra)))))
  (testing "the report without the escapers would fail them"
    (with-redefs [briko-json/escape-hidden identity
                  render/edn-text pr-str]
      (is (seq (raw-hidden (report-output "json"))))
      (is (seq (raw-hidden (report-output "edn")))))))

(def ^:private any-code-point
  "Any code point, surrogates included, so a generated string can hold a lone
   surrogate; weighted towards the hidden classes and the edges of ASCII."
  (gen/frequency [[3 (gen/choose 0 0x7f)]
                  [2 (gen/elements (mapcat #(.toArray (.codePoints ^String %)) hostile-parts))]
                  [1 (gen/elements [(int \") (int \\) (int \u) 0x2028 0xe0001])]
                  [2 (gen/choose 0x80 0xffff)]
                  [1 (gen/choose 0x10000 0x10ffff)]]))

(def ^:private any-string
  (gen/fmap #(apply code-point-string %) (gen/vector any-code-point 0 24)))

(def ^:private round-trips
  (prop/for-all [ks (gen/vector any-string 0 4)
                 vs (gen/vector any-string 0 4)]
    (let [data {:extra (zipmap ks vs) :list vs}
          json-out (detective/json-report data)
          edn-out (render/edn-text data)]
      (and (= [] (raw-hidden json-out))
           (= [] (raw-hidden edn-out))
           (= (briko-json/parse-string (briko-json/write-string data)) (briko-json/parse-string json-out))
           (= data (edn/read-string {:readers render/edn-readers} edn-out))))))

(deftest any-string-round-trips-through-json-and-edn-without-raw-hidden-code-points
  (let [result (tc/quick-check 300 round-trips :seed 14)]
    (is (:pass? result) (pr-str (select-keys result [:shrunk :seed])))))

(deftest edn-text-does-not-depend-on-print-vars
  (let [data {:rows (vec (range 5)) :ns {:a/b 1 :a/c 2}}]
    (testing "briko.edn prints the data whole under a print length"
      (is (= data (edn/read-string (binding [*print-length* 2] (render/edn-text data))))))
    (testing "pr-str alone would not, so the check can fail"
      (is (not= data (edn/read-string (binding [*print-length* 2] (pr-str data))))))))

(defrecord ^:private Odd [n])

(deftest a-value-edn-has-no-literal-for-still-prints
  (doseq [data [{:ratio 1/3} {:float (float 1.5)}]]
    (is (= (pr-str data) (render/edn-text data)) (pr-str data)))
  (testing "a record prints as the map of its fields, which clojure.edn reads"
    (is (= "{:record {:n 1}}" (render/edn-text {:record (->Odd 1)})))))

(defrecord ^:private Probe [name])

(deftest an-edn-report-writes-what-edn-has-no-literal-for-as-something-it-reads-back
  (let [data {:record (->Probe "web")
              :instant (java.time.Instant/parse "2026-11-30T12:00:00Z")
              :date (java.time.LocalDate/of 2026 11 30)
              :float (float 1.5)
              :object (java.io.File. "/tmp/x")
              :spaced (keyword "a b")
              :ratio 1/2}
        read (edn/read-string {:readers render/edn-readers} (render/edn-text data))]
    (is (= {:name "web"} (:record read)) "a record as the map of its fields")
    (is (= #inst "2026-11-30T12:00:00Z" (:instant read)) "an Instant as an #inst")
    (is (= "2026-11-30" (:date read)) "another java.time value as its string")
    (is (= 1.5 (:float read)) "a float as a double")
    (is (= "/tmp/x" (:object read)) "any other object as its string")
    (is (= (keyword "a b") (:spaced read)) "a keyword that would not read as itself through its tag")
    (is (= 1/2 (:ratio read)))))

(deftest an-edn-report-without-exotic-values-keeps-them-exactly
  (let [data {:record (->Probe (str "a" (char 0x202e)))}
        out (render/edn-text data)]
    (is (= [] (raw-hidden out)))
    (is (= {:record {:name (str "a" (char 0x202e))}} (edn/read-string out)))))

(deftest a-pretty-edn-text-reads-back-and-ends-its-last-line
  (let [data {:rows (vec (for [i (range 20)] {:name (str "row-" i) :n i}))
              :hidden (str "x" (char 0x200b))}
        out (binding [*print-length* 3] (render/edn-pretty data))]
    (is (str/ends-with? out "\n"))
    (is (every? #(<= (count %) 72) (str/split-lines out)))
    (is (= [] (raw-hidden out)))
    (is (= data (edn/read-string {:readers render/edn-readers} out)))))
