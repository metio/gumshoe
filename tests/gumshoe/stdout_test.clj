;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns gumshoe.stdout-test
  (:require [briko.terminal.fake :as fake]
            [briko.text :as text]
            [clojure.string]
            [clojure.test :refer [deftest is testing]]
            [gumshoe.stdout :as stdout]))

(deftest data-table-test
  (testing "aligns labels and keeps insertion order"
    (is (= (str "cluster : kube.example.org\n"
                "node    : worker-1")
           (stdout/data-table {:cluster "kube.example.org"
                               :node "worker-1"}))))
  (testing "renders nothing for empty data"
    (is (= "" (stdout/data-table {})))))

(deftest table-test
  (testing "aligns columns to their widest cell and trims trailing padding"
    (is (= (str "NAMESPACE  POD         STATUS\n"
                "moodle     web-1       Running\n"
                "keycloak   keycloak-0  CrashLoopBackOff")
           (stdout/table [["NAMESPACE" :ns] ["POD" :pod] ["STATUS" :status]]
                         [{:ns "moodle" :pod "web-1" :status "Running"}
                          {:ns "keycloak" :pod "keycloak-0" :status "CrashLoopBackOff"}]))))
  (testing "an accessor may be a function of the row, not just a key"
    (is (= (str "POD    RESTARTS\n"
                "web-1  3")
           (stdout/table [["POD" :pod] ["RESTARTS" (comp str :restarts)]]
                         [{:pod "web-1" :restarts 3}]))))
  (testing "the header widens a column when it is wider than every cell"
    (is (= (str "CONTAINER  IMAGE\n"
                "a          nginx")
           (stdout/table [["CONTAINER" :c] ["IMAGE" :img]]
                         [{:c "a" :img "nginx"}]))))
  (testing "a cell carrying ANSI codes still lines up (column width excludes escapes)"
    (let [out (stdout/table [["NAME" :name] ["STATUS" :status]]
                            [{:name "a" :status "[31mbad[0m"}
                             {:name "longername" :status "ok"}])
          lines (clojure.string/split-lines (text/strip-escapes out))]
      (is (apply = (map #(clojure.string/index-of %2 %1)
                        ["STATUS" "bad" "ok"] lines))
          "the STATUS column starts at the same offset on every row despite ANSI codes")))
  (testing "no rows render nothing"
    (is (= "" (stdout/table [["A" :a]] [])))))

(deftest shorten-path-test
  (let [home (System/getProperty "user.home")]
    (testing "a path under home is shortened to ~, staying copy-pasteable"
      (is (= "~/.cache/gitlibs/x.edn" (stdout/shorten-path (str home "/.cache/gitlibs/x.edn")))))
    (testing "the home directory itself becomes ~"
      (is (= "~" (stdout/shorten-path home))))
    (testing "a sibling that merely shares the home prefix is left alone"
      (is (= (str home "-sibling/x") (stdout/shorten-path (str home "-sibling/x")))
          "matching must be on a path boundary, not a raw string prefix"))
    (testing "a path outside home is unchanged"
      (is (= "/etc/hosts" (stdout/shorten-path "/etc/hosts"))))))

(deftest choose-width-test
  (testing "captured output keeps the fixed width, whatever the terminal says"
    (is (= 80 (stdout/choose-width {:live? false :columns 200})))
    (is (= 80 (stdout/choose-width {}))))
  (testing "a live terminal uses its columns"
    (is (= 100 (stdout/choose-width {:live? true :columns 100}))))
  (testing "a live terminal whose size cannot be read gets the fixed width"
    (is (= 80 (stdout/choose-width {:live? true}))))
  (testing "a live width is clamped"
    (is (= 120 (stdout/choose-width {:live? true :columns 300})))
    (is (= 60 (stdout/choose-width {:live? true :columns 20}))))
  (testing "an explicit override wins everywhere, clamped too"
    (is (= 100 (stdout/choose-width {:override 100 :live? false})))
    (is (= 70 (stdout/choose-width {:override 70 :live? true :columns 110})))
    (is (= 120 (stdout/choose-width {:override 500})))))

(defn- decided
  "The output decisions on a terminal answering from script."
  [script]
  (let [t (fake/terminal script)]
    (stdout/with-terminal t
      {:color? (stdout/colors-enabled?)
       :width (stdout/width)
       :results-width (stdout/results-wrap-width)
       :terminal-columns (stdout/terminal-columns)})))

(deftest widths-are-read-through-the-terminal
  (testing "a terminal on stderr gives COLUMNS, then its size, clamped"
    (is (= 100 (:width (decided {:tty {:stderr true} :env {"COLUMNS" "100"} :size [40 90]}))))
    (is (= 90 (:width (decided {:tty {:stderr true} :env {"COLUMNS" "wide"} :size [40 90]}))))
    (is (= 120 (:width (decided {:tty {:stderr true} :size [40 300]}))))
    (is (= 300 (:terminal-columns (decided {:tty {:stderr true} :size [40 300]})))
        "a repainted line fits the real terminal, unclamped"))
  (testing "captured output keeps the fixed width, whatever COLUMNS says"
    (is (= 80 (:width (decided {:env {"COLUMNS" "200"} :size [40 200]}))))
    (is (nil? (:results-width (decided {:tty {:stderr true} :env {"COLUMNS" "200"}})))
        "captured results are not wrapped"))
  (testing "GUMSHOE_WIDTH wins wherever output goes, clamped"
    (is (= 100 (:width (decided {:env {"GUMSHOE_WIDTH" "100"}}))))
    (is (= 100 (:results-width (decided {:env {"GUMSHOE_WIDTH" "100"}}))))
    (is (= 70 (:width (decided {:tty {:stderr true} :env {"GUMSHOE_WIDTH" "70" "COLUMNS" "110"}}))))
    (is (= 80 (:width (decided {:env {"GUMSHOE_WIDTH" "auto"}}))) "an unreadable override is ignored"))
  (testing "the terminal is read only for what is asked"
    (let [t (fake/terminal {:tty {:stdout true :stderr true}})]
      (stdout/with-terminal t (stdout/colors-enabled?))
      (is (not-any? #{[:window-size]} (fake/calls t)) "colour never asks for the size"))))

(deftest colour-is-read-through-the-terminal
  (is (true? (:color? (decided {:tty {:stdout true}}))) "a terminal on stdout gets colour")
  (is (false? (:color? (decided {:tty {:stderr true}}))) "a captured stdout does not")
  (is (false? (:color? (decided {:tty {:stdout nil}}))) "a stdout that cannot be told does not")
  (is (false? (:color? (decided {:tty {:stdout true} :env {"NO_COLOR" "1"}}))))
  (is (true? (:color? (decided {:tty {:stdout true} :env {"NO_COLOR" ""}}))) "an empty NO_COLOR is unset")
  (is (false? (:color? (decided {:tty {:stdout true} :env {"TERM" "dumb"}}))))
  (is (true? (:color? (decided {:env {"FORCE_COLOR" "1"}}))) "FORCE_COLOR colours a captured stdout")
  (is (true? (:color? (decided {:env {"FORCE_COLOR" "1" "NO_COLOR" "1"}}))) "FORCE_COLOR wins over NO_COLOR")
  (is (false? (stdout/with-terminal (fake/terminal {:env {"FORCE_COLOR" "1"}})
                (stdout/disable-colors!)
                (stdout/colors-enabled?)))
      "--no-color wins over everything"))

(deftest a-run-reads-the-terminal-once
  (let [t (fake/terminal {:tty {:stdout true}})]
    (stdout/with-terminal t
      (stdout/with-run-terminal
        (stdout/disable-colors!)
        (stdout/colors-enabled?))
      (is (true? (stdout/no-color-requested?)) "a run started inside another shares its decisions"))
    (is (= (fake/calls (doto (fake/terminal {:tty {:stdout true}}) stdout/observe))
           (fake/calls t))
        "the terminal is asked what one observation asks")))

(defn- stderr-of
  "What f prints on stderr."
  [f]
  (let [err (java.io.StringWriter.)]
    (binding [*err* err] (f))
    (str err)))

(deftest rules-fill-the-width-test
  (doseq [w [60 80 117]]
    (binding [stdout/*width* w]
      (is (= w (count (clojure.string/trimr (stderr-of stdout/print-section-marker)))) (str "marker at " w))
      (is (= w (text/columns (clojure.string/trimr (stderr-of #(stdout/print-section "Findings"))))) (str "section at " w))
      (is (every? #(<= (text/columns %) w)
                  (clojure.string/split-lines (stderr-of #(stdout/print-section (apply str (repeat 200 "x"))))))
          "a long title is elided within the width"))))

(deftest hanging-test
  (testing "unwrapped when there is no width"
    (is (= "        hint: a b c" (stdout/hanging "        " "hint: " "a b c" nil))))
  (testing "wrapped under the text"
    (let [text "the management cluster cannot reach the workload cluster's API server, so nothing is reconciled"
          lines (clojure.string/split-lines (stdout/hanging "        " "hint: " text 60))]
      (is (< 1 (count lines)))
      (is (clojure.string/starts-with? (first lines) "        hint: the management"))
      (is (every? #(clojure.string/starts-with? % "              ") (rest lines)) "continuations sit under the text")
      (is (every? #(<= (count %) 60) lines))
      (is (= text (clojure.string/join " " (map clojure.string/trim (cons (subs (first lines) 14) (rest lines))))) "no word is lost"))))

(deftest the-spinner-animates-only-on-a-live-stderr-test
  (testing "stderr decides, not stdout or FORCE_COLOR"
    (is (true? (stdout/animate? {:stderr-terminal? true})))
    (is (false? (stdout/animate? {:stderr-terminal? false})) "`2> run.log` gets the line once")
    (is (false? (stdout/animate? {:stderr-terminal? true :no-color? true})))
    (is (false? (stdout/animate? {:stderr-terminal? true :no-color-flag? true}))))
  (testing "off a live stderr the message is printed once, with no carriage-return frames"
    (let [err (java.io.StringWriter.)
          result (stdout/with-terminal (fake/terminal {:env {"FORCE_COLOR" "1"} :tty {:stdout true}})
                   (binding [*err* err]
                     (stdout/with-spinner "listing pods" #(do (Thread/sleep 250) :done))))]
      (is (= :done result))
      (is (= "listing pods\n" (str err)))
      (is (not (clojure.string/includes? (str err) "\r"))))))

(def ^:private diagnostic-calls
  "One call per printing helper. Everything they print is diagnostic chatter,
   which belongs on stderr so a result on stdout stays clean."
  {#'stdout/err-println #(stdout/err-println "a" "line")
   #'stdout/with-spinner #(stdout/with-spinner "reading pods" (constantly :done))
   #'stdout/print-section-marker #(stdout/print-section-marker)
   #'stdout/print-section #(stdout/print-section "Pods")
   #'stdout/print-banner #(stdout/print-banner stdout/red "stop")
   #'stdout/ok #(stdout/ok "fine")
   #'stdout/error #(stdout/error "broken")
   #'stdout/warn #(stdout/warn "careful")
   #'stdout/check-ok #(stdout/check-ok "can connect to" "host")
   #'stdout/check-error #(stdout/check-error "cannot connect to" "host")
   #'stdout/line #(stdout/line :done "migrated")
   #'stdout/item #(stdout/item :not-yet "restored")
   #'stdout/note #(stdout/note "a" "note")
   #'stdout/detail #(stdout/detail "kubectl" "get" "pods")
   #'stdout/banner #(stdout/banner :failure "stop")
   #'stdout/selected #(stdout/selected "Node" "w-1")
   #'stdout/print-data-table #(stdout/print-data-table {:node "w-1"})
   #'stdout/print-table #(stdout/print-table [["POD" :pod]] [{:pod "web-1"}])
   #'stdout/print-command #(stdout/print-command "kubectl" "get" "pods")
   #'stdout/child-warnings #(stdout/child-warnings ["Warning: v1 Endpoints is deprecated"])})

(def ^:private non-printing
  "The public vars that print nothing: formatters returning strings, colour
   and width settings."
  #{#'stdout/fixed-width #'stdout/choose-width #'stdout/*width* #'stdout/width
    #'stdout/results-wrap-width #'stdout/disable-colors! #'stdout/colors-enabled?
    #'stdout/no-color-requested? #'stdout/with-terminal #'stdout/observe #'stdout/terminal
    #'stdout/with-run-terminal #'stdout/call-with-run-terminal #'stdout/attended?
    #'stdout/stdout-terminal? #'stdout/stderr-animates? #'stdout/*output*
    #'stdout/hanging #'stdout/shorten-path #'stdout/red #'stdout/green #'stdout/yellow
    #'stdout/blue #'stdout/bold #'stdout/animate? #'stdout/data-table #'stdout/table #'stdout/context
    #'stdout/*in-task-list* #'stdout/terminal-columns
    #'stdout/unknown-terminal-columns})

(deftest every-public-helper-is-classified
  (is (= (set (vals (ns-publics 'gumshoe.stdout)))
         (into non-printing (keys diagnostic-calls)))
      "a new helper is either a printer with a stream test below or prints nothing"))

(deftest diagnostics-go-to-stderr-and-leave-stdout-empty
  (doseq [[helper call] diagnostic-calls]
    (testing (str (symbol helper))
      (let [out (java.io.StringWriter.)
            err (java.io.StringWriter.)]
        (binding [*out* out *err* err] (call))
        (is (= "" (str out)) "nothing reaches stdout")
        (is (not (clojure.string/blank? (str err))) "the text reaches stderr")))))
