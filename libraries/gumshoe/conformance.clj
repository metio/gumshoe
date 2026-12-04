;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns gumshoe.conformance
  "The rules every book and library follows, checked statically: each file
   parses, carries a license, and documents its namespace; each book enters
   the harness exactly once, describes itself, and documents its options
   without colliding aliases; no file destructures namespace-name-map as a
   vector. gumshoe's own conformance test runs these, and a
   casebook runs the same checks against its own books and libraries from a
   bb task:

     verify {:doc \"Checks the casebook's books and libraries\"
             :requires ([gumshoe.conformance :as conformance])
             :task (conformance/verify! {})}

   Each book is also loaded without running, so a symbol it names that
   resolves to nothing fails the gate instead of the run.

   Every mutation spec a book or library defines is judged as it evaluates -
   what a book hands mutation/book, playbook/book or dispatch/book, each
   stage of what it hands firebook/book (see gumshoe.firebook/stages), and
   what a library var holds - against the part of its contract that needs no
   cluster: a confirmation action an operator can read, whether it is
   destructive, its :prerequisites, an :effect, and a :verify or a stated
   reason for having none,

     :no-verify \"the session is the result; nothing is left to check\"

   A destructive spec also needs a guard the engine judges again after the
   confirmation - a :refusal, a :problems, a :precondition, or a subject it reads again
   and pins - or a stated reason for having none,

     :no-guard \"the effect itself refuses a target that moved\"

   Those findings are notes unless the caller passes :guards :require, as
   gumshoe's own gate does.

   Every detective a library holds in a var and every detective a book
   hands detective/book, its :scope resolved from the registry, must
   declare an evidence key under :requires, :joins, :consults or :judges,
   the keys detective/unread? reads: one that declares none is never
   marked unread and reports a clean result over evidence nobody read. A
   book without :collect reads only its detectives' :requires keys, so a
   key one of them joins, consults or judges that none requires is unread
   on every run. Both are :detective findings unless the caller passes
   :detectives :advise. A book with :collect fills its own keys;
   evidence-key-problems judges them against the evidence a test's
   collection returned.

   A casebook that names its specs, each with the scenario that drives it
   (the map gumshoe.testing.plan takes), has their post-checks judged by
   gumshoe.verify/fail-closed-findings: none may hold on a cluster that
   does not answer, only one declaring :verifies-absence? may hold on one
   that answers that nothing exists, and none may hold because a read went
   silent. The scenario's reads are answered by a script, a cluster
   holding every object by default, and HTTP reads as an unreachable host,
   so nothing reaches a cluster or a host.

   Every object a spec declares under :touches (see gumshoe.touches) must
   be covered by the checklist that runs the spec: :kubectl-can-patch (or
   its -if-served key) names the type of each :patch ref, and
   :kubectl-can-delete the type of each :delete ref, as the plural or as
   plural.group. The checklist of a playbook step is the playbook's whole
   checklist, so a playbook assembled without the derived permissions of
   its steps fails here instead of mid-run.

   A declared :pin is called with a synthetic pick in a namespace of its own
   and must return a ref with a :type and a :name, in the picked namespace
   when the ref has one. A library that cannot be required is reported too,
   since its specs cannot be judged. A casebook that takes a release before
   it has fixed or annotated its specs passes :spec-contract :advise, and
   these findings are printed as notes until it drops the option.

   Three checks read the source for mistakes that otherwise surface only
   when the code runs: a callback destructuring a context key its spec
   never declares (context-key-problems), a kubectl call that does not act
   on the run's kube context (kube-context-problems), and a call into a
   gumshoe namespace with an argument count no arity of the loaded var
   takes (arity-problems). Their findings are notes unless the caller
   passes :context-keys :require, :kube-context :require and
   :arities :require.

   An advisory names something worth a look that the gate does not fail on:
   a mutation book whose spec declares no :recovery, a destructive spec
   without a guard unless :guards :require, an outcome glyph written by hand
   into a printed string unless :glyphs :require (see hand-written-glyphs),
   and, under :spec-contract :advise, the judgements of the mutation specs. gumshoe.mutation prints
   generic guidance when such a change fails after applying an effect, so
   the book works without one; verify! prints the advisories as notes and
   still passes.

   Every check returns findings, {:file :check :message}, rather than
   asserting, so a caller decides how to report them. A file that does not
   parse is reported once as :unparseable and skipped by the structural
   checks, which could only misjudge it.

   A book written as EDN (a .edn file below a book root, see
   gumshoe.edn-book) carries the license header and is loaded as the run
   door loads it - read as plain EDN within gumshoe.edn-reader's bounds,
   compiled by gumshoe.dsl/compile - so a file the run door refuses is a
   :load finding here, and the change it compiles to is judged against the
   same spec contract and guard rule as a Clojure book's spec. The checks
   of Clojure source (namespace, harness call, literal description and
   options) do not apply to it: compile refuses what they would find."
  (:require [babashka.classpath :as classpath]
            [babashka.fs :as fs]
            [clojure.string :as str]
            [edamame.core :as edamame]
            [gumshoe.change :as change]
            [gumshoe.detective :as detective]
            [gumshoe.dispatch :as dispatch]
            [gumshoe.edn-book :as edn-book]
            [gumshoe.edn-reader :as edn-reader]
            [gumshoe.firebook :as firebook]
            [gumshoe.flags :as flags]
            [gumshoe.http :as http]
            [gumshoe.mutation :as mutation]
            [gumshoe.playbook :as playbook]
            [gumshoe.touches :as touches]
            [gumshoe.runbook :as runbook]
            [gumshoe.shell :as shell]
            [gumshoe.testing.commands :as commands]
            [gumshoe.theme :as theme]
            [gumshoe.verify :as verify]))

;; --- files ------------------------------------------------------------------

(def default-paths
  "Where a casebook keeps its books and its libraries, as gumshoe does."
  {:books ["runbooks" "playbooks" "firebooks"]
   :libraries ["libraries"]})

(defn clj-files
  "Every .clj file below the roots, sorted. A root that does not exist holds
   none, so a casebook without playbooks needs no special case."
  [roots]
  (vec (sort (for [root roots
                   :when (fs/directory? root)
                   file (fs/glob root "**.clj")]
               (str file)))))

(defn edn-book?
  "Whether a book file is written as EDN rather than Clojure."
  [file]
  (str/ends-with? (str file) ".edn"))

(defn book-files
  "Every book file below the roots, sorted: each .clj file, and each .edn
   file, a book written as EDN. Every .edn file below a book root is a book,
   so a misspelt one is refused by the gate instead of skipped; data a
   casebook's books read lives outside its book roots."
  [roots]
  (vec (sort (for [root roots
                   :when (fs/directory? root)
                   file (fs/glob root "**.{clj,edn}")]
               (str file)))))

(def ^:private parse-options
  ;; Every reader macro the Clojure reader accepts is enabled, so only a file
  ;; Clojure cannot read reports as unparseable. :auto-resolve accepts
  ;; ::keyword and ::alias/keyword (a file using clojure.spec, say): the checks
  ;; inspect structure only, so any resolution that does not throw will do.
  {:fn true :regex true :deref true :quote true :var true :syntax-quote true
   :read-cond :allow :features #{:clj :bb}
   :auto-resolve (fn [alias] (if (= :current alias) 'current alias))})

(defn parse
  "{:file :forms} for a file that parses, {:file :error <reason>} for one that
   does not."
  [file]
  (try
    {:file file :forms (edamame/parse-string-all (slurp file) parse-options)}
    (catch StackOverflowError _
      {:file file :error "nests too deep to read"})
    (catch Exception e
      {:file file :error (ex-message e)})))

(defn forms-of
  "The parsed forms of a file; throws when it does not parse."
  [file]
  (let [{:keys [forms error]} (parse file)]
    (if error
      (throw (ex-info (format "%s does not parse: %s" file error) {:file file}))
      forms)))

;; --- reading a book's structure ---------------------------------------------

(defn ns-form
  [forms]
  (first (filter #(and (seq? %) (= 'ns (first %))) forms)))

(defn- find-def
  [forms name]
  (some #(when (and (seq? %) (= 'def (first %)) (= name (second %)))
           (nth % 2 nil))
        forms))

(def harness-calls
  "The ways a book enters the harness: the raw runbook config, or one of the
   declarative specs that build a runbook config internally."
  #{'runbook/execute! 'mutation/book 'detective/book 'playbook/book 'dispatch/book 'firebook/book})

(defn- harness-call?
  "Whether a form calls the harness, through the usual alias or the full
   namespace name: (runbook/execute! ...), (gumshoe.mutation/book ...)."
  [form]
  (and (seq? form)
       (symbol? (first form))
       (some? (namespace (first form)))
       (contains? harness-calls
                  (symbol (last (str/split (namespace (first form)) #"\."))
                          (name (first form))))))



(defn execute-config
  "The config form a book passes to the harness at its top level."
  [forms]
  (some #(when (harness-call? %) (second %)) forms))

(def ^:private shared-options
  "Options merged in from libraries, by the symbol books use for them."
  {'detective/output-option {:output {:desc "Report format" :alias :o}}})

(defn- option-maps
  [options-form]
  (cond
    (map? options-form) [options-form]
    (and (seq? options-form) (#{'merge 'flags/merge-ordered} (first options-form)))
    (mapcat option-maps (rest options-form))
    ;; (flags/ordered :k {..} ..): flag and option pairs
    (and (seq? options-form) (= 'flags/ordered (first options-form)) (even? (count (rest options-form))))
    [(into {} (map vec (partition 2 (rest options-form))))]
    ;; (select/options select {..}): the select's own options are derived
    ;; complete, so only the book's explicit map is read here
    (and (seq? options-form) (= 'select/options (first options-form)))
    (mapcat option-maps (drop 2 options-form))
    (symbol? options-form) [(get shared-options options-form {})]
    :else []))

(def ^:private known-option-keys
  #{:desc :alias :default :require :coerce :validate})

(defn- shared-spec?
  "A config written as (merge <shared spec> {...}): a book running a step its
   library defines, naming its own :description beside it."
  [config]
  (and (seq? config) (= 'merge (first config)) (symbol? (second config))))

(defn- literal-config
  [config]
  (cond
    (map? config) config
    (and (seq? config) (= 'merge (first config))) (apply merge (filter map? (rest config)))
    :else nil))

;; --- checks -----------------------------------------------------------------

(defn- finding
  [file check message]
  {:file file :check check :message message})

(defn unparseable
  "A file that does not parse cannot be required or run."
  [parsed]
  (for [{:keys [file error]} parsed
        :when error]
    (finding file :unparseable (str "does not parse: " error))))

(defn- load-error
  "Why a book does not load, with the line it stopped at when the reader or
   analyser says."
  [e]
  (let [{:keys [line column]} (ex-data e)
        message (or (ex-message e) (str e))]
    (if line
      (format "does not load: %s (line %d%s)" message line (if column (str ", column " column) ""))
      (str "does not load: " message))))

(defn- load-book
  "Loads a book with runbook/*loading* bound, so the harness hands back the
   book's config instead of running it. Returns {:file :error} for a book
   that does not load, else {:file :specs :detective-specs :option-maps},
   where :detective-specs are the specs it handed detective/book and :specs are the
   specs the book handed to mutation/book, playbook/book, dispatch/book and
   firebook/book, each as [builder spec], captured as the builders received them, so a
   spec built with merge, toggle/pair or a library function is seen as it
   runs. :option-maps are the option maps the book declared, as a builder
   or runbook/execute! received them, before a builder joins them with
   options of its own."
  [file]
  (let [captured (atom [])
        declared (atom [])
        configs (atom [])
        detective-specs (atom [])
        capture (fn [builder original]
                  (fn [spec] (swap! captured conj [builder spec]) (original spec)))
        declare (fn [original]
                  (fn [spec] (swap! declared conj spec) (original spec)))
        execute! runbook/execute!
        detective-book detective/book
        error (try
                (with-redefs [mutation/book (declare (capture :mutation mutation/book))
                              playbook/book (declare (capture :playbook playbook/book))
                              dispatch/book (declare (capture :dispatch dispatch/book))
                              firebook/book (declare (capture :firebook firebook/book))
                              detective/book (declare (fn [spec]
                                                        (swap! detective-specs conj spec)
                                                        (detective-book spec)))
                              runbook/execute! (fn [config] (swap! configs conj config) (execute! config))]
                  (binding [runbook/*loading* true]
                    (if (edn-book? file)
                      (edn-book/book file)
                      (load-file file))))
                nil
                (catch Throwable e
                  (if (edn-reader/refused? e)
                    (str "does not load: " (:reason (ex-data e)))
                    (load-error e))))]
    (if error
      {:file file :error error}
      {:file file
       :specs @captured
       :detective-specs @detective-specs
       ;; a builder's spec holds what the book declared; runbook/execute!
       ;; receives it already joined by the builder
       :option-maps (vec (keep :options (concat (or (seq @declared) @configs)
                                                (mapcat :steps @declared))))})))

(defn- add-classpath!
  [classpath]
  (when (seq classpath)
    (classpath/add-classpath (str/join java.io.File/pathSeparator (map str classpath)))))

(defn load-books
  "load-book for each of books, after adding the directories `:classpath`
   lists to the classpath."
  [books {:keys [classpath]}]
  (add-classpath! classpath)
  (mapv load-book books))

(defn- load-findings
  [loaded]
  (for [{:keys [file error]} loaded
        :when error]
    (finding file :load error)))

(defn unloadable
  "Every book that does not load. Each is loaded in this process with
   runbook/*loading* bound, so the harness hands back the book's config
   instead of running it, and an unresolvable symbol, a missing namespace or
   a failing top-level form is reported with the book named. `:classpath`
   lists directories added to the classpath first, such as a casebook's
   libraries when the caller's classpath lacks them."
  ([books] (unloadable books {}))
  ([books opts]
   (vec (load-findings (load-books books opts)))))

(defn- option-order-message
  [sizes]
  (str (if (= 1 (count sizes))
         (format "lists its %d options out of order in --help" (first sizes))
         (format "lists the options of %d of its option maps (%s options) out of order in --help"
                 (count sizes) (str/join " and " [(str/join ", " (butlast sizes)) (last sizes)])))
       ": a map literal or a merge of more than eight loses their order; build them with flags/ordered and join them with flags/merge-ordered"))

(defn option-order-findings
  "One finding per book file with an option map that has lost the order its
   options were written in (see flags/order-lost?), so --help lists them in
   hash order: a map literal of more than eight options, or a plain merge
   past eight. A book that declares several such maps, its own and those of
   the specs or steps it merges, is still one finding, naming the size of
   each distinct map, so a count of these findings is a count of books. An
   EDN book is left out: plain EDN has no way to write an ordered map."
  [loaded]
  (let [lost (for [{:keys [file option-maps]} loaded
                   :when (not (edn-book? file))
                   options option-maps
                   :when (flags/order-lost? options)]
               [file options])]
    (for [file (distinct (map first lost))
          :let [maps (distinct (keep (fn [[f options]] (when (= f file) options)) lost))]]
      (finding file :option-order (option-order-message (mapv count maps))))))

;; REUSE-IgnoreStart -- the tag every file must carry, not a declaration of this one.
(defn missing-license
  "A file without an SPDX license identifier, or without `license` when given."
  [files license]
  (let [tag (str "SPDX-License-Identifier: " license)]
    (for [file files
          :when (not (str/includes? (slurp file) tag))]
      (finding file :license (if license
                               (str "is missing its SPDX header for " license)
                               "is missing its SPDX header")))))
;; REUSE-IgnoreEnd

(defn undocumented-namespaces
  [parsed]
  (for [{:keys [file forms]} parsed
        :when forms
        :let [form (ns-form forms)
              problem (cond
                        (nil? form) "has no ns form"
                        (not (string? (nth form 2 nil))) "has no namespace docstring")]
        :when problem]
    (finding file :namespace-docstring problem)))

(defn harness-entries
  "A book enters the harness exactly once. Every call in the file counts,
   nested ones too, so a second entry hidden in a helper is found; a mention
   in a docstring or a comment is not a call."
  [parsed-books]
  (for [{:keys [file forms]} parsed-books
        :when forms
        :let [entries (count (filter harness-call? (tree-seq coll? seq (vec forms))))]
        :when (not= 1 entries)]
    (finding file :harness
             (format "enters the harness %d times; a book enters it exactly once (%s)"
                     entries (str/join ", " (sort (map str harness-calls)))))))

(defn undescribed-books
  [parsed-books]
  (for [{:keys [file forms]} parsed-books
        :when forms
        :let [form (execute-config forms)
              config (literal-config form)]
        problem (cond
                  (not (map? config))
                  ["must pass a literal config map, or (merge <spec> {...}), to the harness"]

                  :else
                  (concat
                   (when-not (string? (:description config))
                     ["needs a :description"])
                   ;; a runbook declares :action, a mutation or playbook
                   ;; :select, a detective :detectives or a :scope, a
                   ;; dispatcher :routes, a firebook :manifests or :ignite;
                   ;; a shared spec carries its own
                   (when-not (or (shared-spec? form)
                                 (some #(contains? config %) [:action :select :detectives :scope :routes :manifests :ignite]))
                     ["needs an :action (runbook), :select (mutation, playbook), :detectives/:scope (detective), :routes (dispatcher) or :manifests/:ignite (firebook)"])))]
    (finding file :description problem)))

(defn option-problems
  "Every option carries a :desc and only known keys, and no two options share
   an alias; :h belongs to the harness's --help everywhere."
  [parsed-books]
  (for [{:keys [file forms]} parsed-books
        :when forms
        :let [maps (option-maps (or (find-def forms 'options)
                                    (:options (execute-config forms))))
              aliases (concat [:h]
                              (for [option-map maps
                                    [_ spec] option-map
                                    :when (and (map? spec) (:alias spec))]
                                (:alias spec)))]
        problem (concat
                 (for [option-map maps
                       [option spec] option-map
                       :when (map? spec)
                       problem [(when-not (string? (:desc spec))
                                  (str "option " option " has no :desc"))
                                (when-let [unknown (seq (remove known-option-keys (keys spec)))]
                                  (str "option " option " uses unknown option keys " (vec unknown)))]
                       :when problem]
                   problem)
                 (when (not= (count aliases) (count (distinct aliases)))
                   [(str "has colliding option aliases: " (vec aliases))]))]
    (finding file :options problem)))

;; namespace-name-map and its deprecated alias split-namespace-name return
;; the map {:namespace .. :name ..}. A vector binding of either throws only
;; when the call runs - inside an :effect that is mid-procedure, after earlier
;; effects applied - so the gate finds the binding in the source instead.

(def ^:private map-returning-fns
  #{"namespace-name-map" "split-namespace-name"})

(defn- map-returning-call?
  [form]
  (and (seq? form)
       (symbol? (first form))
       (contains? map-returning-fns (name (first form)))))

(defn map-destructured-as-vector
  "A binding that destructures the map namespace-name-map returns as a
   vector, (let [[ns name] (kubectl/namespace-name-map target)] ..), in a
   let, a for or doseq :let, a loop or any other binding vector."
  [parsed]
  (for [{:keys [file forms]} parsed
        :when forms
        node (tree-seq coll? seq (vec forms))
        :when (vector? node)
        [binding init] (partition 2 node)
        :when (and (vector? binding) (map-returning-call? init))]
    (finding file :destructuring
             (format "binds %s to the vector %s, but it returns the map {:namespace .. :name ..}; destructure it by key"
                     (first init) binding))))

;; --- hand-written outcome glyphs ----------------------------------------------

(def printing-calls
  "The calls whose string arguments reach the terminal: the printing core
   functions and gumshoe.stdout's printers and colour helpers, by name, through
   any alias. A glyph literal anywhere inside such a call is drawn by hand
   instead of by the theme."
  #{"print" "println" "printf" "format" "str" "err-println"
    "print-section" "print-banner" "banner" "line" "item" "note" "detail"
    "ok" "error" "warn" "check-ok" "check-error" "print-command"
    "red" "green" "yellow" "blue" "bold"})

(defn- printing-call?
  [form]
  (and (seq? form)
       (symbol? (first form))
       (contains? printing-calls (name (first form)))))

(defn- theme-namespace?
  "Whether a file is the theme itself, the one place a glyph literal belongs."
  [forms]
  (= 'gumshoe.theme (second (ns-form forms))))

(defn- test-file?
  "Whether a file sits below a tests directory, where a glyph literal is the
   expected output a test compares against."
  [file]
  (boolean (re-find #"(^|/)tests/" (str file))))

(defn- glyphs-in
  "The theme glyphs in the string literals anywhere inside form, in order of
   appearance, each once."
  [form glyphs]
  (->> (tree-seq coll? seq form)
       (filter string?)
       (mapcat (fn [s] (filter #(str/includes? s %) glyphs)))
       distinct))

(defn default-glyphs
  "The glyphs hand-written-glyphs looks for: every non-ASCII outcome glyph of
   the built-in themes, plus the common variants (see
   gumshoe.theme/outcome-glyphs). Themes a plugin registers are left out, so
   the verdict does not depend on which plugins happened to load."
  []
  (theme/outcome-glyphs (map theme/resolve-theme [theme/default-theme theme/ascii-theme theme/plain-theme])))

(defn hand-written-glyphs
  "A glyph that marks an outcome - a tick, a cross, a warning, an hourglass, a
   box, the info bullet - written as a literal in a string a book or library
   prints (see printing-calls), rather than taken from the theme with
   gumshoe.stdout/line, item or banner, or gumshoe.theme/glyph. Such a glyph
   ignores the theme: under :ascii it still prints the emoji, and a reader
   sees two marks for one meaning. One finding per printing call, outermost
   call only, naming its line. The theme namespace and files below a tests
   directory are exempt."
  ([parsed] (hand-written-glyphs parsed (default-glyphs)))
  ([parsed glyphs]
   (for [{:keys [file forms]} parsed
         :when (and forms (not (theme-namespace? forms)) (not (test-file? file)))
         call (letfn [(outermost [form]
                        (cond
                          (printing-call? form) [form]
                          (coll? form) (mapcat outermost (if (map? form) (mapcat identity form) form))
                          :else []))]
                (mapcat outermost forms))
         :let [found (glyphs-in call glyphs)]
         :when (seq found)]
     (finding file :glyph
              (format "line %s prints %s by hand in (%s ...); let the theme draw it with gumshoe.stdout/line or item and an outcome, or gumshoe.theme/glyph"
                      (or (:row (meta call)) "?")
                      (str/join " " found)
                      (first call))))))

(defn- mutation-book-call?
  [form]
  (and (harness-call? form)
       (= "book" (name (first form)))
       (= "mutation" (last (str/split (namespace (first form)) #"\.")))))

(defn without-recovery
  "Advisory: mutation books whose spec is a literal map without :recovery. A
   spec built by merge or by a library may carry one from elsewhere, which a
   static read cannot see, so only a literal map is judged."
  [parsed-books]
  (for [{:keys [file forms]} parsed-books
        :when forms
        :let [call (some #(when (mutation-book-call? %) %) forms)
              spec (second call)]
        :when (and (map? spec) (not (contains? spec :recovery)))]
    (finding file :recovery
             "declares no :recovery, so a failure after an applied effect prints only the engine's generic guidance; say what the change leaves behind and how to undo it")))

;; --- the contract of a mutation spec ---------------------------------------
;;
;; A spec is data whose callbacks run only when its book runs against a
;; cluster, so an omission in it surfaces mid-change. These checks judge the
;; evaluated spec - what mutation/book, playbook/book or dispatch/book
;; receives, and what a library var holds - so a spec built with merge,
;; toggle/pair or a library function is judged as it runs.

(defn- callable?
  [x]
  (or (fn? x) (var? x)))

(defn- non-blank?
  [x]
  (and (string? x) (not (str/blank? x))))

(defn contract-problems
  "What a mutation spec omits of the part of its contract a gate can judge
   without a cluster, as messages: a confirmation action an operator can read,
   whether it is destructive, its prerequisites, an effect, and a post-check
   or the reason it has none, given as :no-verify \"why\"."
  [{:keys [confirm prerequisites effect verify no-verify] :as spec}]
  (remove nil?
          [(when-not (non-blank? (:action confirm))
             "has no confirmation action an operator can read (:confirm {:action \"...\"})")
           (when-not (boolean? (:destructive? confirm))
             "does not state whether it is destructive (:confirm {:destructive? true or false}), so a change that deletes would be confirmed with a bare keypress")
           (when-not (map? prerequisites)
             "declares no :prerequisites, so a missing permission is found partway through, after earlier effects applied")
           (when-not (callable? effect)
             "declares no :effect")
           (cond
             (and (some? verify) (contains? spec :no-verify))
             "declares a :verify and a :no-verify reason for having none; drop the reason"
             (callable? verify) nil
             (non-blank? no-verify) nil
             (contains? spec :no-verify)
             ":no-verify must be a string saying why the spec has no post-check"
             :else
             "has no post-check (:verify) and states no reason for having none (:no-verify \"why\")")]))

(defn guard-problems
  "What a spec, as gumshoe.change/normalize maps it, lacks to act only on
   the target the operator confirmed, as messages. A destructive spec needs
   a guard the engine judges again after the confirmation: a :refusal (or a
   :problems or a :precondition, which normalize folds into it), which
   judges the state read again then, or a
   subject (:subject, :subjects, :pin), which is read again and refused when
   it was deleted, replaced or changed. A spec with neither states why, as
   :no-guard \"why\". A spec that is not destructive needs no guard."
  [{:keys [confirm refusal subjects no-guard] :as spec}]
  (let [guarded? (or (some? refusal) (boolean (seq subjects)))
        reason? (contains? spec :no-guard)]
    (cond
      (and guarded? reason?)
      ["declares a guard (:refusal, :problems, :precondition, :subject, :subjects or :pin) and a :no-guard reason for having none; drop the reason"]

      (and reason? (not (non-blank? no-guard)))
      [":no-guard must be a string saying why the spec judges nothing again after the confirmation"]

      (and (true? (:destructive? confirm)) (not guarded?) (not reason?))
      [(str "is destructive and judges nothing again after the confirmation, so it acts on a target whose state"
            " moved while the operator read the prompt; declare a :refusal or :problems over that state, a :subject or"
            " :subjects to pin, or :no-guard \"why\"")]

      :else [])))

(def probe-namespace
  "The namespace of the synthetic pick a declared :pin is called with."
  "gumshoe-probe-namespace")

(def ^:private probe-name "gumshoe-probe-name")

(defn pin-probes
  "The contexts a declared :pin is called with, one per shape a pick in
   probe-namespace may take under select: \"<namespace>/<name>\" for a
   :namespaced select; that or the bare namespace for a :one or :many
   select, whose candidates may be either. Each carries the flags that name
   the pick and, with a :subject, the ref its parser makes of the pick and no
   object, as the engine hands a pin before anything is read."
  [spec {:keys [mode flag namespace-flag name-flag] :as select}]
  (let [subject (change/pick-subject (change/normalize spec))
        qualified (str probe-namespace "/" probe-name)
        picks (case mode
                :namespaced [qualified]
                :many [[qualified] [probe-namespace]]
                [qualified probe-namespace])]
    (for [target picks]
      (merge {:context "gumshoe-probe-context" :cluster "gumshoe-probe-cluster"
              :target target
              :opts (cond-> {:namespace probe-namespace}
                      flag (assoc flag target)
                      namespace-flag (assoc namespace-flag probe-namespace)
                      name-flag (assoc name-flag probe-name))}
             (when (and subject (not= :many mode))
               {:ref (try (mutation/subject-ref subject select target) (catch Exception _ nil))
                :object nil})))))

(defn pin-problems
  "What is wrong with a spec's declared :pin, judged by calling it with
   pin-probes, as messages. It must return a ref carrying a :type and a
   :name; a ref with a namespace must carry the picked one, since a pin that
   ignores it fingerprints another namespace's object, and nothing says so.
   A pin that returns nil for every probe pins nothing until derived values
   it reads exist, which the engine permits, and is not judged."
  [spec select]
  (when-some [pin (change/pin (change/normalize spec))]
    (if-not (callable? pin)
      ["declares a :pin that is not a function"]
      (let [results (for [ctx (pin-probes spec select)]
                      (try {:ref (pin ctx)} (catch Throwable e {:error (or (ex-message e) (str e))})))
            refs (keep :ref results)
            complete (filter #(and (map? %) (non-blank? (:type %)) (non-blank? (:name %))) refs)]
        (cond
          (every? :error results)
          [(format "has a :pin that throws for a pick in namespace %s: %s" probe-namespace (:error (first results)))]

          (and (seq refs) (empty? complete))
          [(format "has a :pin that returns %s for a pick in namespace %s, which is no ref with a :type and a :name"
                   (pr-str (first refs)) probe-namespace)]

          (and (some :namespace complete) (not-any? #(= probe-namespace (:namespace %)) complete))
          [(format "has a :pin that returns namespace %s for a pick in namespace %s, so it would fingerprint another namespace's object"
                   (pr-str (some :namespace complete)) probe-namespace)]

          :else nil)))))

(defn permission-problems
  "What the checklist that runs a spec, as gumshoe.change/normalize maps
   it, leaves out of its :touches declaration, as messages: each declared
   object whose type the permission its verb needs does not name (see
   gumshoe.touches/covers?). checklist is the :prerequisites the book
   checks before the spec runs, the spec's own when nil. A spec the
   derivation reached is covered by construction; one whose checklist was
   assembled from something else - a playbook or dispatcher whose
   prerequisites leave out what a step declares - would pass its preflight
   and fail on the object partway through."
  [spec checklist]
  (for [{:keys [verb ref]} (touches/uncovered (:touches spec) (or checklist (:prerequisites spec)))
        :let [needed (touches/permission-key verb ref)
              always (get-in touches/verbs [verb :always])]]
    (format "%s %s %s, and the checklist that runs it does not name %s under %s, so a role without the right passes the preflight and fails on it mid-run"
            ({:patch "patches" :delete "deletes"} verb) (:type ref) (:name ref) (:type ref)
            (if (= needed always) always (str needed " or " always)))))

(defn- change-step?
  [x]
  (and (map? x) (contains? x :effect) (not (contains? x :pause))))

(defn specs-in
  "The mutation specs a value holds, as {:name :spec :select}, named after
   `name`: a playbook's change steps, a dispatcher's routes, a spec itself
   (a map with an :effect, as a playbook tells a change step), or the specs
   among a map's values, such as the :on and :off of a toggle/pair. :select
   is what picks the spec's subject: its own, else the enclosing one's. A
   playbook's step carries :checklist, the playbook's whole checklist
   (gumshoe.playbook/all-prerequisites), unless joining it throws, which
   the book's loading reports."
  [name value select]
  (cond
    (not (map? value)) nil

    (contains? value :steps)
    (let [select (or (:select value) select)
          checklist (try (playbook/all-prerequisites value) (catch clojure.lang.ExceptionInfo _ nil))]
      (for [[i step] (map-indexed vector (:steps value))
            :when (change-step? step)]
        (cond-> {:name (str name " step " (inc i) (when (:title step) (str " " (pr-str (:title step)))))
                 :spec step
                 :select (or (:select step) select)}
          checklist (assoc :checklist checklist))))

    (contains? value :routes)
    (mapcat (fn [[k route]] (specs-in (str name " route " k) (dispatch/playbook-of route) (or (:select value) select)))
            (sort-by (comp str key) (:routes value)))

    (change-step? value) [{:name name :spec value :select (or (:select value) select)}]

    :else
    (for [[k v] (sort-by (comp str key) value)
          :when (change-step? v)]
      {:name (str name " " k) :spec v :select (or (:select v) select)})))

(defn firebook-specs
  "The change specs a firebook spec runs, one per stage, named
   \"<name> :ignite\" and \"<name> :extinguish\": every stage of a firebook
   changes something, and each is a mutation spec the engine runs (see
   gumshoe.firebook/stages). A spec firebook/drill-spec refuses has none
   here; the book then does not load, which unloadable reports."
  [name spec]
  (when-let [drill (try (firebook/drill-spec spec) (catch clojure.lang.ExceptionInfo _ nil))]
    (for [[stage stage-spec] (sort-by key (firebook/stages drill))]
      {:name (str name " " stage) :spec stage-spec :select (:select stage-spec)})))

(defn captured-specs
  "The specs a book handed the harness builders (see load-book), named after
   the book's namespace. A spec handed to mutation/book is one whether or not
   it carries an :effect; one handed to firebook/book is its stages."
  [book-name captured]
  (mapcat (fn [[builder spec]]
            (case builder
              :mutation (when (map? spec) [{:name (str book-name) :spec spec :select (:select spec)}])
              :firebook (when (map? spec) (firebook-specs (str book-name) spec))
              (specs-in (str book-name) spec nil)))
          captured))

(defn var-specs
  "The specs the vars of a loaded namespace hold, named ns/var, in name
   order. Private vars count: a library builds a playbook's steps from them."
  [ns-sym]
  (when-let [ns (find-ns ns-sym)]
    (mapcat (fn [[var-name v]]
              (let [value (try @v (catch Throwable _ nil))]
                (specs-in (str ns-sym "/" var-name) value nil)))
            (sort-by (comp str key) (ns-interns ns)))))

(defn spec-problems
  "contract-problems, pin-problems and permission-problems of one spec,
   {:spec :select :checklist}, judged on the canonical change map, so an
   alias and its canonical key get the same findings. A spec
   gumshoe.change/normalize refuses has that refusal as its one problem."
  [{:keys [spec select checklist]}]
  (let [{:keys [canonical refused]} (try {:canonical (change/normalize spec)}
                                         (catch clojure.lang.ExceptionInfo e
                                           (if (change/invalid? e) {:refused (ex-message e)} (throw e))))]
    (if refused
      [(str "is refused: " refused)]
      (concat (contract-problems canonical) (pin-problems canonical select)
              (permission-problems canonical checklist)))))

(defn spec-guard-problems
  "guard-problems of one spec, {:spec}, judged on the canonical change map.
   A spec gumshoe.change/normalize refuses has none here: spec-problems
   reports the refusal."
  [{:keys [spec]}]
  (let [canonical (try (change/normalize spec)
                       (catch clojure.lang.ExceptionInfo e
                         (if (change/invalid? e) nil (throw e))))]
    (when canonical (guard-problems canonical))))

(defn- contains-spec?
  "Whether spec holds every entry of library-spec as the same value, as
   (merge library-spec {...}) does."
  [spec library-spec]
  (and (not (identical? spec library-spec))
       (every? (fn [[k v]] (identical? v (get spec k ::absent))) library-spec)))

(defn- judged-findings
  "A `check` finding per problem (problems-of item) names, against the file
   that defines the spec. A spec that a book builds by merging a library
   spec inherits that spec's problems, which are reported once, against the
   library."
  [check problems-of specs library-specs]
  (let [library-problems (mapv (fn [l] [(:spec l) (set (problems-of l))]) library-specs)]
    (for [{:keys [file name spec] :as item} specs
          :let [inherited (into #{} (comp (filter #(contains-spec? spec (first %))) (mapcat second))
                                library-problems)]
          problem (problems-of item)
          :when (not (inherited problem))]
      (finding file check (str "mutation spec " name " " problem)))))

(defn spec-findings
  "A finding per problem of each spec (see spec-problems), against the file
   that defines it, from {:file :name :spec :select}. A spec that a book
   builds by merging a library spec inherits that spec's problems, which are
   reported once, against the library."
  ([specs] (spec-findings specs []))
  ([specs library-specs] (judged-findings :spec-contract spec-problems specs library-specs)))

(defn guard-findings
  "A :guard finding per problem of spec-guard-problems for each spec, from
   {:file :name :spec}, inheriting as spec-findings does."
  ([specs] (guard-findings specs []))
  ([specs library-specs] (judged-findings :guard spec-guard-problems specs library-specs)))

(defn- distinct-specs
  "specs without a spec value seen before, so a spec reached through a book
   and through the var it came from is judged once."
  [specs]
  (let [seen (java.util.IdentityHashMap.)]
    (filter (fn [{:keys [spec]}]
              (when-not (.containsKey seen spec)
                (.put seen spec true)
                true))
            specs)))

(defn library-specs
  "The specs the library files define, from the vars of each one's
   namespace, required here, as {:file :name :spec :select}, and a :load
   finding, {:file :finding}, for a library that cannot be required."
  [parsed-libraries]
  (for [{:keys [file forms]} parsed-libraries
        :when forms
        :let [ns-sym (second (ns-form forms))]
        :when (symbol? ns-sym)
        :let [error (try (require ns-sym) nil (catch Throwable e (load-error e)))]
        item (if error
               [{:file file :finding (finding file :load error)}]
               (map #(assoc % :file file) (var-specs ns-sym)))]
    item))

(defn book-specs
  "The specs of the loaded books (see load-book), as {:file :name :spec
   :select}: what each handed the harness builders, else, for a book that
   hands a runbook its config, the specs its namespace's vars hold."
  [loaded parsed-books]
  (let [ns-of (into {} (for [{:keys [file forms]} parsed-books :when forms]
                         [file (second (ns-form forms))]))
        ;; an EDN book has no namespace and is named by its file
        ns-of (fn [file] (if (edn-book? file) file (ns-of file)))]
    (for [{:keys [file specs error]} loaded
          :when (not error)
          :let [book-ns (ns-of file)]
          spec (if (seq specs)
                 (captured-specs book-ns specs)
                 (when (symbol? book-ns) (var-specs book-ns)))]
      (assoc spec :file file))))

(defn contract-findings
  "spec-findings and guard-findings for the specs the libraries and loaded
   books define, each judged once, and a :load finding for each library
   that cannot be required."
  [loaded parsed-books parsed-libraries]
  (let [libraries (library-specs parsed-libraries)
        library-specs (remove :finding libraries)
        specs (distinct-specs (concat library-specs (book-specs loaded parsed-books)))]
    (concat (keep :finding libraries)
            (spec-findings specs library-specs)
            (guard-findings specs library-specs))))

;; --- detectives ---------------------------------------------------------------
;;
;; detective/unread? reads exactly :requires, :joins, :consults and :judges. A
;; detective that declares none of them is never marked unread, whatever the
;; cluster did: over an evidence map nobody filled it reports no findings, and
;; a report with no findings is what an operator reads as a clean result.

(def evidence-key-kinds
  "The keys of a detective that name the evidence it reads, the ones
   detective/unread? judges."
  [:requires :joins :consults :judges])

(def harness-evidence-keys
  "The evidence every scan carries besides what its detectives read: the
   time, the cluster, the operator's configuration (gumshoe.detective's
   evidence base) and the parsed options scan! adds."
  #{:now "cluster" "config" "options"})

(defn detective?
  "Whether x is a detective: a map with a :name and a :detect function."
  [x]
  (and (map? x) (contains? x :name) (let [d (:detect x)] (or (fn? d) (var? d)))))

(defn detectives-in
  "The detectives value holds: itself when it is one, its elements when it
   is a non-empty sequential collection of them, else none."
  [value]
  (cond
    (detective? value) [value]
    (and (sequential? value) (seq value) (every? detective? value)) (vec value)
    :else nil))

(defn declared-keys
  "The evidence keys detective names under evidence-key-kinds, each once,
   in that order."
  [detective]
  (vec (distinct (mapcat #(let [v (get detective %)] (when (and (coll? v) (not (map? v))) v))
                         evidence-key-kinds))))

(defn detective-problems
  "What makes detective unable to be marked unread: an evidence-key kind
   that is not a list of keys (a string under :requires is read as its
   characters), and no evidence key declared at all. Pure over the
   detective map."
  [detective]
  (let [malformed (for [kind evidence-key-kinds
                        :let [v (get detective kind)]
                        :when (and (some? v) (or (not (coll? v)) (map? v)))]
                    (format "declares %s as %s, which is not a list of evidence keys" kind (pr-str v)))]
    (concat malformed
            (when (empty? (declared-keys detective))
              [(str "declares no evidence key: its :requires, :joins, :consults and :judges are all empty, "
                    "so detective/unread? can never mark it unread, and over evidence nobody filled "
                    "it reports no findings, which reads as a clean result")]))))

(defn unprovided-keys
  "The evidence keys detective declares that `provided`, the set of keys a
   book's evidence holds, lacks, as {:key :kind}, in declaration order.
   Such a key is nil on every run: a check joining it is unread on every
   run, and one that requires, consults or judges it alone is too."
  [detective provided]
  (let [provided (set provided)]
    (vec (distinct (for [kind evidence-key-kinds
                         k (let [v (get detective kind)] (when (and (coll? v) (not (map? v))) v))
                         :when (not (contains? provided k))]
                     {:key k :kind kind})))))

(defn undeclared-reads
  "The evidence keys of `evidence` that no detective of `detectives`
   declares, leaving out harness-evidence-keys and `not-reads`, the keys a
   collection fills with something other than a read (a host list from
   the options, a threshold). A read nobody declares does not mark any
   check unread when it does not answer, so every check that reads it
   through its :detect looks read. Sorted by printed key."
  ([detectives evidence] (undeclared-reads detectives evidence #{}))
  ([detectives evidence not-reads]
   (let [declared (set (mapcat declared-keys detectives))]
     (vec (sort-by pr-str (for [k (keys evidence)
                                :when (not (or (harness-evidence-keys k) (contains? (set not-reads) k)
                                               (declared k)))]
                            k))))))

(defn evidence-key-problems
  "The evidence-key problems of a book's detectives against the evidence
   its collection returned: {:declared-unprovided [{:detective :key :kind}]
   :undeclared [key ..]} (see unprovided-keys and undeclared-reads). Pure,
   so a casebook test calls it over the evidence its :collect returns
   against stubbed reads, the one place a book's own evidence keys are
   known. opts: :not-reads (see undeclared-reads)."
  ([detectives evidence] (evidence-key-problems detectives evidence {}))
  ([detectives evidence {:keys [not-reads]}]
   (let [provided (into harness-evidence-keys (keys evidence))]
     {:declared-unprovided (vec (for [d detectives
                                      u (unprovided-keys d provided)]
                                  (assoc u :detective (:name d))))
      :undeclared (undeclared-reads detectives evidence (or not-reads #{}))})))

(defn read-keys
  "The evidence a detective book without :collect hands its detectives:
   harness-evidence-keys and one read per key the detectives' :requires
   name (gumshoe.detective/collect-evidence!), so a key only :joins,
   :consults or :judges names is never read."
  [detectives]
  (into harness-evidence-keys (mapcat #(let [v (:requires %)] (when (and (coll? v) (not (map? v))) v)))
        detectives))

(defn var-detectives
  "The detectives the vars of a loaded namespace hold, as {:name :detective},
   named ns/var and the detective's :name, in var-name order."
  [ns-sym]
  (when-let [ns (find-ns ns-sym)]
    (for [[var-name v] (sort-by (comp str key) (ns-interns ns))
          :let [value (try @v (catch Throwable _ nil))]
          d (detectives-in value)]
      {:name (str ns-sym "/" var-name " " (pr-str (:name d))) :detective d})))

(defn library-detectives
  "The detectives the library files define in vars, required here, as
   {:file :name :detective}. A library that cannot be required is
   reported by contract-findings."
  [parsed-libraries]
  (for [{:keys [file forms]} parsed-libraries
        :when forms
        :let [ns-sym (second (ns-form forms))]
        :when (symbol? ns-sym)
        :when (try (require ns-sym) true (catch Throwable _ false))
        item (var-detectives ns-sym)]
    (assoc item :file file)))

(defn- resolved-detectives
  "The detectives a detective/book spec runs, its :scope's resolved from
   the registry now, as the book resolves them when it runs; none when the
   scope cannot be resolved here."
  [{:keys [scope detectives]}]
  (vec (filter map? (try (detective/book-detectives scope (when (sequential? detectives) detectives))
                         (catch Throwable _ nil)))))

(defn book-detectives
  "The detectives each loaded book hands detective/book, its :scope's
   resolved from the registry as the book resolves them when it runs, as
   {:file :name :detective}. A scope that cannot be resolved here
   contributes nothing."
  [loaded]
  (for [{:keys [file detective-specs error]} loaded
        :when (not error)
        spec detective-specs
        d (resolved-detectives spec)]
    {:file file :name (pr-str (:name d)) :detective d}))

(defn- distinct-detectives
  "items without a detective value seen before, so a detective a book
   lists from a library var is judged once, against the library."
  [items]
  (let [seen (java.util.IdentityHashMap.)]
    (filter (fn [{:keys [detective]}]
              (when-not (.containsKey seen detective)
                (.put seen detective true)
                true))
            items)))

(defn unread-key-findings
  "A :detective finding per key a detective of a book without :collect
   declares under :joins, :consults or :judges and none of the book's
   detectives :requires: such a book reads only the :requires keys (see
   read-keys), so the key is nil on every run and the check is unread on
   every run, judging nothing."
  [loaded]
  (for [{:keys [file detective-specs error]} loaded
        :when (not error)
        spec detective-specs
        :when (nil? (:collect spec))
        :let [resolved (resolved-detectives spec)
              provided (read-keys resolved)]
        d resolved
        {:keys [key kind]} (unprovided-keys d provided)]
    (finding file :detective
             (format "detective %s declares %s under %s, which this book never reads: without :collect it reads only the keys its detectives' :requires name, so the check is unread on every run and judges nothing"
                     (pr-str (:name d)) (pr-str key) kind))))

(defn detective-findings
  "A :detective finding per problem (detective-problems) of each detective
   the libraries define in vars and the loaded books hand detective/book,
   each judged once, against the library when a book lists a library's
   detective, then the unread-key-findings of the books without :collect."
  [loaded parsed-libraries]
  (let [items (distinct-detectives (concat (library-detectives parsed-libraries) (book-detectives loaded)))]
    (vec (concat (for [{:keys [file name detective]} items
                       problem (detective-problems detective)]
                   (finding file :detective (str "detective " name " " problem)))
                 (distinct (unread-key-findings loaded))))))

;; --- post-checks that fail closed ---------------------------------------------
;;
;; verify/fail-closed-findings judges post-checks against a cluster that does
;; not answer, one that answers that nothing exists, and every mixed world.
;; Post-checks come from a spec's :verify over the context its :derive phase
;; makes, so a casebook names each spec with the scenario that drives it, the
;; scenario map gumshoe.testing.plan takes.

(def ^:private unreachable
  {:reachable false :error "conformance sends no HTTP request; the host reads as unreachable"})

(defn- present-world
  "What a cluster holding every object a command reads answers (see
   gumshoe.verify/answer :present)."
  [& argv]
  (verify/answer :present (vec argv)))

(defn- without-http
  "The result of thunk with gumshoe.http's requests answered as an
   unreachable host answers, so nothing a spec reads reaches a host."
  [thunk]
  (with-redefs [http/request (fn [& _] unreachable)
                http/fetch-lines! (fn [& _] unreachable)]
    (thunk)))

(defn scenario-post-checks
  "The post-checks spec's :verify returns for scenario, over the context
   its :derive phase makes for the scenario's :target and :opts on the
   connection :context and :cluster (\"ctx\" and \"cluster\" when absent),
   as gumshoe.mutation/derived-context makes it: {:checks [..]}, or
   {:problem <why>} when the spec has no :verify, the pick is refused, a
   read of the :derive phase did not answer, or :verify throws. The
   commands both run are answered by the scenario's :answers, a function
   of the argv returning gumshoe.shell/execute's result shape as
   gumshoe.testing.commands/answering takes it, else as a cluster holding
   every object it reads answers; an HTTP request reads as an unreachable
   host. Nothing reaches a cluster or a host."
  [spec {:keys [target opts context cluster answers] :or {context "ctx" cluster "cluster"}}]
  (let [spec (change/normalize spec)
        verify-fn (:verify spec)]
    (if-not verify-fn
      {:problem "has no :verify, so it has no post-check to judge"}
      (without-http
       #(shell/with-runner (commands/answering (or answers present-world))
          (let [{:keys [ctx refusal unread]} (mutation/derived-context spec {:context context :cluster cluster}
                                                                       target (or opts {}))]
            (cond
              refusal {:problem (str "has no post-check for the scenario: its pick was refused: " refusal)}
              unread {:problem (str "has no post-check for the scenario: a read of its :derive phase did not answer: " unread)}
              :else (try {:checks (vec (verify-fn ctx))}
                         (catch Exception e
                           {:problem (str "has no post-check for the scenario: its :verify threw: " (ex-message e))})))))))))

(defn fail-closed-problem
  "The problem a finding of verify/fail-closed-findings names, in words."
  [{:keys [description answer silent]}]
  (case answer
    :unanswered (format "has a post-check %s that holds on a cluster that does not answer" (pr-str description))
    :absent (format "has a post-check %s that holds on a cluster that answers that nothing exists, and does not declare :verifies-absence? true" (pr-str description))
    :mixed (format "has a post-check %s that holds while the read `%s` goes unanswered, and does not hold once it answers"
                   (pr-str description) (str/join " " silent))))

(defn fail-closed-problems
  "The problems of spec's post-checks for scenario (see
   scenario-post-checks) under verify/fail-closed-findings, in words: a
   scenario that reaches no post-check, an empty list of post-checks
   (nothing was judged), a post-check that is not well-formed, and each
   rule a post-check breaks. opts takes :max-reads, the bound of
   verify/mixed-worlds."
  ([spec scenario] (fail-closed-problems spec scenario {}))
  ([spec scenario {:keys [max-reads]}]
   (let [{:keys [checks problem]} (scenario-post-checks spec scenario)
         malformed (remove verify/well-formed? checks)]
     (cond
       problem [problem]
       (empty? checks) ["returned no post-check for the scenario, so nothing was judged"]
       (seq malformed) (for [c malformed]
                         (format "has a post-check that is not well-formed: %s" (pr-str (if (map? c) (dissoc c :check :over :each) c))))
       :else (mapv fail-closed-problem
                   (without-http #(verify/fail-closed-findings checks (cond-> {} max-reads (assoc :max-reads max-reads)))))))))

(defn- entry-specs
  "The specs a :fail-closed entry names, as {:file :name :spec}, or one
   {:file :problem} when it names none: a :spec symbol is resolved and the
   specs its value holds are taken (specs-in), as is a :spec map; a :book
   is loaded as conformance loads books and the specs it hands the harness
   builders are taken (captured-specs). :only keeps the one spec of that
   name, as findings name specs."
  [{:keys [spec book only] :as entry}]
  (let [found (cond
                (symbol? spec)
                (let [v (try (requiring-resolve spec) (catch Throwable _ nil))
                      file (or (some-> v meta :file str) (str spec))]
                  (if v
                    {:file file :specs (map #(assoc % :file file) (specs-in (str spec) @v nil))}
                    {:file (str spec) :problem (str "names " spec ", which does not resolve to a var")}))

                (map? spec)
                {:file "the :fail-closed option"
                 :specs (map #(assoc % :file "the :fail-closed option") (specs-in "given as a map" spec nil))}

                (string? book)
                (let [{:keys [error specs]} (load-book book)]
                  (if error
                    {:file book :problem error}
                    {:file book :specs (map #(assoc % :file book) (captured-specs book specs))}))

                :else
                {:file "the :fail-closed option"
                 :problem (str "names neither a :spec nor a :book: " (pr-str (dissoc entry :scenario)))})
        specs (cond->> (:specs found) only (filter #(= only (:name %))))]
    (cond
      (:problem found) [found]
      (seq specs) specs
      only [{:file (:file found)
             :problem (format "names no mutation spec %s; it holds %s" (pr-str only)
                              (str/join ", " (map (comp pr-str :name) (:specs found))))}]
      :else [{:file (:file found) :problem "names no mutation spec"}])))

(defn fail-closed-findings
  "A :fail-closed finding per problem (fail-closed-problems) of each spec
   the entries name, each with its entry's :scenario:

     [{:spec 'casebook.steps/suspend :scenario {:target \"apps/moodle\"}}
      {:book \"runbooks/flux/reset.clj\" :scenario {:target \"flux-system/apps\"}}]

   An entry names a spec by a :spec symbol, a library var holding a spec,
   a toggle/pair or a playbook (every spec it holds is judged), by a
   :spec map, or by a :book file, whose specs are those it hands
   mutation/book, playbook/book, dispatch/book or firebook/book; :only
   keeps one of them by the name a finding gives it, such as a playbook's
   step. :max-reads bounds verify/mixed-worlds. An
   entry that names nothing to judge is a finding too, since the casebook
   asked for a judgement it did not get."
  [entries]
  (vec (for [{:keys [scenario max-reads] :as entry} entries
             {:keys [file name spec problem]} (entry-specs entry)
             message (if problem
                       [(str "fail-closed entry " problem)]
                       (map #(str "mutation spec " name " " %)
                            (fail-closed-problems spec (or scenario {}) {:max-reads max-reads})))]
         (finding file :fail-closed message))))

;; --- source checks: context keys, the kube context, call arities ------------
;;
;; A callback, a kubectl call and a call into gumshoe each fail only when
;; the code that makes them runs, which for a change is after the operator
;; confirmed it. These checks read the source: what a callback destructures
;; against what its spec declares, which kube context a kubectl call is
;; handed, and how many arguments a gumshoe function is called with against
;; the arities its loaded var declares.

(defn- call-head
  [form]
  (when (and (seq? form) (symbol? (first form))) (first form)))

(defn- call-head*
  "The head of a call form whatever it is, a keyword included."
  [form]
  (when (seq? form) (first form)))

(defn- code-nodes
  "Every node of forms that is code: quoted forms and (comment ...) blocks
   hold data or prose, so nothing below them is visited. A map is visited
   through its keys and values."
  [forms]
  (tree-seq (fn [x] (and (coll? x) (not (#{'quote 'comment} (call-head x)))))
            (fn [x] (if (map? x) (mapcat identity x) (seq x)))
            (vec forms)))

(defn- line-of
  [form]
  (or (:row (meta form)) "?"))

(defn require-aliases
  "{alias namespace} for every libspec of the ns form's :require that names
   an :as alias, from a file's parsed forms."
  [forms]
  (into {}
        (for [clause (rest (ns-form forms))
              :when (and (seq? clause) (= :require (first clause)))
              spec (rest clause)
              :when (and (vector? spec) (symbol? (first spec)))
              :let [alias (some (fn [[k v]] (when (= :as k) v)) (partition 2 1 (rest spec)))]
              :when (symbol? alias)]
          [alias (first spec)])))

(defn resolve-symbol
  "The fully qualified symbol a namespaced symbol names under aliases (see
   require-aliases): its alias resolved, or itself when its namespace is no
   alias. nil for a symbol without a namespace."
  [aliases sym]
  (when-let [ns-part (and (symbol? sym) (namespace sym))]
    (symbol (str (get aliases (symbol ns-part) ns-part)) (name sym))))

;; context keys

(def ^:private context-producers
  "The keys of a spec that put names into the context its callbacks see."
  [:derive :recheck :values :reads])

(def context-callbacks
  "The keys of a spec whose function receives the change's context."
  [:refusal :precondition :problems :items :announce :effect :verify :done :satisfied? :pin :subjects])

(defn- fn-literal?
  [form]
  (contains? #{'fn 'fn*} (call-head form)))

(defn- fn-arities
  "[[params body..] ..] of a fn literal, each arity's parameter vector and
   body."
  [form]
  (let [tail (drop-while #(not (or (vector? %) (seq? %))) (rest form))]
    (if (vector? (first tail))
      [tail]
      (filter #(and (seq? %) (vector? (first %))) tail))))

(defn- fn-bodies
  [form]
  (mapcat rest (fn-arities form)))

(defn- destructured-keys
  "The keys a fn literal destructures from the map its first parameter
   receives, in any arity: its :keys, and each {local :key} entry. nil for a
   form that is no fn literal or takes no map."
  [form]
  (when (fn-literal? form)
    (not-empty
     (into (sorted-set)
           (for [[params] (fn-arities form)
                 :let [binding (first params)]
                 :when (map? binding)
                 k (concat (for [s (:keys binding) :when (symbol? s)]
                             (keyword (namespace s) (name s)))
                           (for [[local k] binding :when (and (symbol? local) (keyword? k))] k))]
             k)))))

(defn- built-keys
  "The keys a body is seen to build: the keys of every keyword-keyed map
   literal in it and every key an assoc in it names. Over-approximate on
   purpose, so a key it counts as built can only let a read through."
  [body]
  (into #{}
        (mapcat (fn [node]
                  (cond
                    (and (map? node) (seq node) (every? keyword? (keys node))) (keys node)
                    (= "assoc" (some-> (call-head node) name)) (filter keyword? (take-nth 2 (drop 2 node)))
                    :else nil)))
        (code-nodes body)))

(defn defined-keys
  "{name keys} for every defn and defn- of the parsed files: the keys its
   body builds (see built-keys), by the function's bare name, so a :derive
   that merges a helper's map produces that helper's keys whatever alias
   calls it."
  [parsed]
  (into {}
        (for [{:keys [forms]} parsed
              form (code-nodes forms)
              :when (and (#{'defn 'defn-} (call-head form)) (symbol? (second form)))]
          [(name (second form)) (built-keys (drop 2 form))])))

(defn- produced-by
  "The keys a :derive or :recheck fn literal produces, from its own body and
   the helpers of `index` it calls; nil when that is unknown: a value that
   is no fn literal, or one whose body builds no map literal, which
   delegates the whole context to code read elsewhere."
  [index form]
  (when (fn-literal? form)
    (let [bodies (fn-bodies form)
          own (built-keys bodies)]
      (when (seq own)
        (into own (mapcat #(when (symbol? %) (get index (name %)))) (code-nodes bodies))))))

(defn spec-context-keys
  "Pure: the context keys the callbacks of a spec map literal destructure
   that neither the engine binds (gumshoe.change/context-keys) nor the spec
   declares - its :values and :reads names and what its :derive and
   :recheck build - as [callback key] pairs. `index` holds the keys helper
   functions build (see defined-keys). nil when what the spec declares is
   unknown: a :values or :reads that is no map literal, or a :derive or
   :recheck whose keys cannot be read off the source (see produced-by)."
  [index spec]
  (let [named (for [k [:values :reads] :when (contains? spec k)] (get spec k))
        built (for [k [:derive :recheck] :when (contains? spec k)] (produced-by index (get spec k)))]
    (when (and (every? map? named) (every? some? built))
      (let [declared (into change/context-keys (concat (mapcat keys named) (apply concat built)))]
        (for [callback context-callbacks
              k (destructured-keys (get spec callback))
              :when (not (declared k))]
          [callback k])))))

(defn- spec-literal?
  "A map literal that declares context, so what its callbacks read can be
   judged against it: a :derive, :recheck, :values or :reads beside at
   least one callback."
  [node]
  (and (map? node)
       (some #(contains? node %) context-producers)
       (some #(contains? node %) context-callbacks)))

(defn context-key-problems
  "A :context-key finding for each context key a callback of a spec map
   literal destructures that nothing gives it (see spec-context-keys): such
   a key is nil whenever the callback runs, so a :refusal keyed on it
   refuses nothing and a :verify keyed on it checks nothing. Helpers are
   looked up in the parsed files themselves."
  [parsed]
  (let [index (defined-keys (filter :forms parsed))]
    (for [{:keys [file forms]} parsed
          :when forms
          node (code-nodes forms)
          :when (spec-literal? node)
          [callback k] (spec-context-keys index node)]
      (finding file :context-key
               (format "line %s: the %s of a spec destructures %s, which the engine does not bind and the spec's :derive, :values, :reads and :recheck do not declare, so it is always nil"
                       (line-of node) callback k)))))

;; the kube context

(declare threads-expanded)

(def kubeconfig-readers
  "The functions that read the kubeconfig's current context as it stands
   now, which may differ from the context the run pinned."
  '#{gumshoe.kubectl/current-context gumshoe.kubectl/current-cluster})

(def ^:private argv-heads
  "Calls that build an argument vector rather than run it."
  #{"concat" "into" "conj"})

(def ^:private non-running-heads
  "Calls whose literal \"kubectl\" argument is a value compared or an
   argument vector built, not a program run."
  (into #{"=" "not=" "identical?" "contains?" "starts-with?" "ends-with?" "includes?" "case" "condp"}
        argv-heads))

(defn- program-of
  "The literal program name a call runs when its first argument (after the
   function an apply names) is a string or begins with one, as in
   (shell/execute \"kubectl\" ...) or (apply run (concat [\"kubectl\"] ...)),
   the vector built by concat, into or conj."
  [form]
  (let [args (if (= "apply" (name (call-head form))) (drop 2 form) (rest form))]
    (loop [x (first args)]
      (cond
        (string? x) x
        (vector? x) (recur (first x))
        (argv-heads (some-> (call-head x) name)) (recur (second x))
        :else nil))))

(defn- names-context?
  "Whether a form hands kubectl a context: a string beginning with
   --context anywhere inside it, or the context itself, as a local named
   context or a (:context ..) lookup, handed to a helper that builds the
   flag."
  [form]
  (boolean (some #(or (and (string? %) (str/starts-with? % "--context"))
                      (= 'context %)
                      (= :context (call-head* %)))
                 (code-nodes [form]))))

(defn- literal-context?
  [x]
  (or (nil? x) (string? x)))

(defn- context-first?
  "Whether an arity of arglists that accepts n arguments takes the kube
   context as its first parameter, named context."
  [arglists n]
  (some (fn [arglist]
          (let [v (vec arglist)
                fixed (vec (take-while #(not= '& %) v))]
            (and (= 'context (first v))
                 (if (= (count fixed) (count v)) (= n (count v)) (>= n (count fixed))))))
        arglists))

(defn- arglists-of
  [qualified]
  (try
    (require (symbol (namespace qualified)))
    (some-> (find-var qualified) meta :arglists)
    (catch Throwable _ nil)))

(defn kube-context-problems
  "A :kube-context finding for each kubectl call that does not act on the
   run's kube context: a read of the kubeconfig's current context (see
   kubeconfig-readers), a gumshoe.kubectl function whose context parameter
   is handed a literal name or nil, and a kubectl run as a program without
   --context, except `kubectl config`, which reads the kubeconfig itself.
   Threading macros are expanded first (see threads-expanded). A book that offers --context, or runs inside a playbook pinned to one,
   and asks the kubeconfig instead acts on whatever cluster the operator's
   shell points at. The run's context is the :context a change hands its
   callbacks, or gumshoe.kube-context/current-context outside a change."
  [parsed]
  (for [{:keys [file forms]} parsed
        :when forms
        :let [aliases (require-aliases forms)]
        node (code-nodes (threads-expanded forms))
        :let [head (call-head node)
              qualified (resolve-symbol aliases head)
              program (when head (program-of node))
              problem (cond
                        (contains? kubeconfig-readers qualified)
                        (format "calls %s, which reads the kubeconfig's current context instead of the run's; take the :context the change hands its callbacks, or gumshoe.kube-context/%s"
                                head (name qualified))

                        (and qualified (= "gumshoe.kubectl" (namespace qualified))
                             (literal-context? (second node)) (next node)
                             (context-first? (arglists-of qualified) (dec (count node))))
                        (format "hands %s the literal context %s instead of the run's" head (pr-str (second node)))

                        (and (= "kubectl" program)
                             (not (non-running-heads (name head)))
                             (not= "config" (let [args (if (= "apply" (name head)) (drop 2 node) (rest node))]
                                              (second args)))
                             (not (names-context? node)))
                        (format "runs kubectl through %s without --context, so it acts on the kubeconfig's current context" head))]
        :when problem]
    (finding file :kube-context (format "line %s %s" (line-of node) problem))))

;; gumshoe call arities

(def ^:private threading-macros
  '[-> ->> some-> some->> cond-> cond->> as-> doto])

(def ^:private threading-heads
  (into #{} (mapcat (fn [m] [m (symbol "clojure.core" (str m))])) threading-macros))

(defn- expand-threading
  "form with every threading macro in it expanded, repeatedly until none is
   left, so a threaded call is seen with the argument the macro inserts."
  [form]
  (let [expanded (if (contains? threading-heads (call-head form))
                   (try (macroexpand form) (catch Throwable _ form))
                   form)]
    (cond
      (not= expanded form) (recur expanded)
      (#{'quote 'comment} (call-head form)) form
      (map-entry? form) (mapv expand-threading form)
      (seq? form) (with-meta (apply list (map expand-threading form)) (meta form))
      (vector? form) (with-meta (mapv expand-threading form) (meta form))
      (map? form) (with-meta (into {} (map (fn [[k v]] [(expand-threading k) (expand-threading v)])) form) (meta form))
      (set? form) (with-meta (into #{} (map expand-threading) form) (meta form))
      :else form)))

(defn threads-expanded
  "Pure: the forms with every threading macro (->, ->>, some->, some->>,
   cond->, cond->>, as->, doto, bare or clojure.core-qualified) expanded
   away, until none is left."
  [forms]
  (mapv expand-threading forms))

(defn accepts?
  "Whether an :arglists value takes n arguments, a variadic arity counting
   for n at or above its fixed parameters."
  [arglists n]
  (boolean
   (some (fn [arglist]
           (let [v (vec arglist)
                 fixed (count (take-while #(not= '& %) v))]
             (if (= fixed (count v)) (= n fixed) (>= n fixed))))
         arglists)))

(defn gumshoe-namespace?
  [ns-sym]
  (str/starts-with? (str ns-sym) "gumshoe."))

(defn arity-problems
  "An :arity finding for each call into a gumshoe namespace (gumshoe.*, by
   alias or fully qualified) whose argument count matches no arity in the
   :arglists of the loaded var. Threading macros are expanded first (see
   threads-expanded). A casebook's own functions are not judged, and a var
   without :arglists or a namespace that cannot be required is skipped. The
   call would otherwise throw an ArityException only when the code making
   it runs."
  [parsed]
  (for [{:keys [file forms]} parsed
        :when forms
        :let [aliases (require-aliases forms)]
        node (code-nodes (threads-expanded (remove #(= 'ns (call-head %)) forms)))
        :let [qualified (resolve-symbol aliases (call-head node))]
        :when (and qualified (gumshoe-namespace? (namespace qualified)))
        :let [arglists (arglists-of qualified)
              n (dec (count node))]
        :when (and (seq arglists) (not (accepts? arglists n)))]
    (finding file :arity
             (format "line %s calls %s with %d argument%s, which matches none of %s"
                     (line-of node) (call-head node) n (if (= 1 n) "" "s")
                     (str/join " " (map pr-str arglists))))))

(defn source-problems
  "context-key-problems, kube-context-problems and arity-problems of the
   files, parsed here."
  [files]
  (let [parsed (mapv parse files)]
    (vec (concat (context-key-problems parsed) (kube-context-problems parsed) (arity-problems parsed)))))

(defn advisories
  "Every advisory for the book files (see without-recovery). None fails the
   gate."
  [{:keys [books]}]
  (vec (without-recovery (keep #(let [parsed (parse %)] (when (:forms parsed) parsed)) (remove edn-book? books)))))

(defn report
  "{:findings :advisories} for the book and library files. :findings holds
   every finding, unparseable ones first. `license` names the SPDX identifier
   every file must carry; without it any identifier will do, and false omits
   the header check for a repository that carries no headers, leaving every
   other check in place. Every book that parses is also loaded (see
   unloadable, which takes :classpath) unless `load?` is false, and the
   mutation specs the books and libraries define are judged against their
   contract (see contract-findings). `spec-contract` :advise reports those
   judgements as advisories instead, for a casebook that takes a gumshoe
   release before it has fixed or annotated its specs. The :guard findings
   (see guard-problems) are advisories unless `guards` is :require, so a
   casebook sees a destructive spec without a guard as a note until it opts
   into failing on it. The :detective findings (see detective-findings)
   fail the gate unless `detectives` is :advise. `fail-closed` names the
   specs whose post-checks are judged against the three fail-closed rules
   of gumshoe.verify, each with the scenario that drives it (see
   fail-closed-findings); its :fail-closed findings always fail the gate.
   The :glyph findings (see hand-written-glyphs) are
   advisories too unless `glyphs` is :require, so a casebook moves its
   hand-written marks onto the theme before the gate holds it to that.
   The source checks are advisories by default as well, each failing the
   gate once its option is :require: `context-keys` for the :context-key
   findings (see context-key-problems), `kube-context` for the
   :kube-context findings (see kube-context-problems), and `arities` for
   the :arity findings (see arity-problems).
   :advisories holds them, every advisory of `advisories`, and the
   :option-order findings of option-order-findings, which only change how
   --help reads."
  [{:keys [books libraries license load? spec-contract detectives fail-closed guards glyphs context-keys kube-context arities] :as opts}]
  (let [edn-books (filter edn-book? books)
        parsed-books (mapv parse (remove edn-book? books))
        parsed-libraries (mapv parse libraries)
        parsed (concat parsed-books parsed-libraries)
        loaded (when-not (false? load?)
                 (load-books (concat (keep #(when (:forms %) (:file %)) parsed-books) edn-books)
                             (select-keys opts [:classpath])))
        contract (when loaded (concat (contract-findings loaded parsed-books parsed-libraries)
                                      (detective-findings loaded parsed-libraries)))
        advise? (= :advise spec-contract)
        noted? (fn [{:keys [check]}]
                 (or (and advise? (= :spec-contract check))
                     (and (= :advise detectives) (= :detective check))
                     (and (not= :require guards) (= :guard check))))
        advised (filter noted? contract)
        hand-glyphs (hand-written-glyphs parsed)
        glyphs-gate? (= :require glyphs)
        source-gate {:context-key context-keys :kube-context kube-context :arity arities}
        source (group-by #(= :require (source-gate (:check %)))
                         (concat (context-key-problems parsed)
                                 (kube-context-problems parsed)
                                 (arity-problems parsed)))]
    {:findings (vec (concat (unparseable parsed)
                            (when-not (false? license)
                              (missing-license (concat books libraries) license))
                            (undocumented-namespaces parsed)
                            (map-destructured-as-vector parsed)
                            (harness-entries parsed-books)
                            (undescribed-books parsed-books)
                            (option-problems parsed-books)
                            (load-findings loaded)
                            (remove noted? contract)
                            (when (seq fail-closed)
                              (add-classpath! (:classpath opts))
                              (fail-closed-findings fail-closed))
                            (when glyphs-gate? hand-glyphs)
                            (get source true)))
     :advisories (vec (concat (without-recovery (filter :forms parsed-books))
                              (option-order-findings loaded)
                              advised
                              (when-not glyphs-gate? hand-glyphs)
                              (get source false)))}))

(defn findings
  "Every finding for the book and library files (see report, which takes the
   same options)."
  [opts]
  (:findings (report opts)))

(defn files-in
  "{:books [...] :libraries [...]}: the book files below the roots of :books
   (see book-files) and the .clj files below those of :libraries, relative to the working directory, default-paths for a
   root not given."
  [{:keys [books libraries]}]
  {:books (book-files (or books (:books default-paths)))
   :libraries (clj-files (or libraries (:libraries default-paths)))})

(defn- with-library-classpath
  "opts with the library roots on :classpath, so a book loads the casebook's
   libraries even where the caller's classpath lacks them."
  [{:keys [libraries] :as opts}]
  (update opts :classpath #(vec (concat % (or libraries (:libraries default-paths))))))

(defn findings-in
  "findings for the files below the roots (see files-in)."
  [opts]
  (findings (merge (with-library-classpath opts) (files-in opts))))

(defn format-finding
  [{:keys [file check message]}]
  (format "%s: %s (%s)" file message (name check)))

(defn report-in
  "report for the files below the roots (see files-in)."
  [opts]
  (report (merge (with-library-classpath opts) (files-in opts))))

(defn verify!
  "Prints every finding below the roots (see files-in) and throws an ex-info
   carrying :babashka/exit 1 when there is any, so a bb task running it fails
   with the offending files named. Returns the number of files checked
   otherwise. Advisories are printed first, as notes, then one line per check
   counting its advisories and the files they name; they never fail it. opts
   are those of report:

     {:books [\"runbooks\"] :libraries [\"libraries\"] :license \"0BSD\"}

   A casebook that carries no SPDX headers passes :license false, one
   whose mutation specs should be noted rather than fail it :spec-contract
   :advise, one whose detective findings should be noted :detectives
   :advise, one whose post-checks should be judged fail-closed
   :fail-closed [{:spec 'casebook.steps/suspend :scenario {..}}], one that
   fails on a destructive spec without a guard
   :guards :require, one that fails on a hand-written outcome glyph
   :glyphs :require, and one that fails on the source checks
   :context-keys :require, :kube-context :require and :arities :require."
  [opts]
  (let [{:keys [books libraries] :as files} (files-in opts)
        {found :findings advised :advisories} (report (merge (with-library-classpath opts) files))]
    (binding [*out* *err*]
      (doseq [f advised] (println (str "note: " (format-finding f))))
      (doseq [[check notes] (group-by :check advised)]
        (println (format "note: %d %s advisor%s in %d file(s), not gating"
                         (count notes) (name check) (if (= 1 (count notes)) "y" "ies")
                         (count (distinct (map :file notes))))))
      (doseq [f found] (println (format-finding f))))
    (when (seq found)
      (throw (ex-info (format "%d conformance finding(s) in %d file(s)"
                              (count found) (count (distinct (map :file found))))
                      {:babashka/exit 1 :findings found})))
    (println (format "conformance: %d book file(s) and %d library file(s) checked, no findings"
                     (count books) (count libraries)))
    (+ (count books) (count libraries))))
