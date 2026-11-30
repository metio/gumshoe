;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns gumshoe.secrets
  "Reading secrets from a password manager at runtime - nothing is ever
   persisted. A plugin seam: a secrets provider knows how to read a password, a
   named field, search for a path, and check existence for one manager. The
   built-ins are :gopass (default), :pass, :passage, and :pasejo; a plugin
   registers more with `register-provider!` - a native Vault/HTTP backend, an
   in-house store - and env.edn `:secrets {:provider :pass}` selects one.

   For a manager not worth a provider, `:secrets {:provider :command ...}` drives
   any CLI by command templates with {path}/{field} substituted in (the :command
   provider). A legacy `:secrets` with bare templates and no :provider is read as
   :command, so older configs keep working."
  (:require [babashka.fs :as fs]
            [briko.paths :as paths]
            [briko.secret :as briko-secret]
            [briko.template :as template]
            [clojure.string :as str]
            [gumshoe.config :as config]
            [gumshoe.shell :as shell]
            [gumshoe.stdout :as stdout]))

;; --- pure helpers ----------------------------------------------------------

(defn resolve-command
  "Pure: fills {path}/{field} placeholders in a command template (an argv vector)
   with the given substitutions, e.g. {:path \"matrix/bot\" :field \"login\"},
   in one pass (briko.template), so a path holding {field} reaches the manager
   as written. A placeholder without a substitution stays as written."
  [argv substitutions]
  (template/render-argv (mapv str argv) (update-vals substitutions str)
                        {:keys (set (keys substitutions)) :unknown :keep}))

(defn first-line
  "The password of a secret, by the pass convention that its first line
   holds it: the first line with surrounding whitespace trimmed, or nil when
   that line is blank (briko.secret/first-line). A secret whose first line
   is blank has no password; the line below it is a field such as
   `login: alice` and is never taken for one."
  [s]
  (briko-secret/first-line s))

(defn field-in
  "The trimmed value of a `name: value` line in a multi-line secret, or nil
   when there is none or its value is blank (briko.secret/field-in) - how
   pass, passage, and pasejo carry named fields (a login, a token) below
   the password."
  [s field-name]
  (briko-secret/field-in s field-name))

(defn matches-term?
  "Pure: whether a store path names `term` as one whole path segment
   (`hosts/a.example.com/admin` names `a.example.com`). A substring is not
   enough: `api/data.example.com` contains `a.example.com`, and its
   credentials must never be sent to a.example.com."
  [term path]
  (let [term (str term)]
    (boolean (and (not (str/blank? term))
                  (some #(= term %) (str/split (str path) #"/"))))))

(defn best-match
  "Pure: the candidate store path for `term`, or nil. Only paths naming the
   term as a whole segment qualify (see matches-term?); among them a path equal
   to the term wins, then one whose last segment is the term, then the rest,
   each group in sorted order so the choice is stable."
  [term candidates]
  (let [term (str term)
        qualifying (->> candidates
                        (map #(str/trim (str %)))
                        (remove str/blank?)
                        (filter #(matches-term? term %))
                        distinct)
        rank (fn [path]
               (cond (= path term) 0
                     (= term (last (str/split path #"/"))) 1
                     :else 2))]
    (first (sort-by (juxt rank identity) qualifying))))

(defn- run
  "The trimmed stdout of the command argv with its nil arguments left out,
   \"\" when it wrote nothing or could not run (gumshoe.shell/stdout-of)."
  [& argv] (apply shell/stdout-of (remove nil? argv)))

;; --- built-in providers ----------------------------------------------------
;; Each is {:name :binary :password :field :candidates :available?}; a plugin adds
;; more with the same shape. :candidates lists the store paths a search for a
;; term may pick from; find-path chooses among them with best-match.

(def gopass
  "gopass has a native password flag, field getter, and fuzzy search."
  {:name :gopass :binary "gopass"
   :password (fn [path] (run "gopass" "show" "--password" path))
   :field (fn [path field] (run "gopass" "show" path field))
   :candidates (fn [term] (str/split-lines (run "gopass" "search" term)))
   :available? (fn [path] (not (str/blank? (run "gopass" "search" path))))})

(defn- home-relative
  "The store directory env-var names, else default-subpath under the home
   directory briko.paths finds ($HOME, then user.home), as pass and passage
   look for it. Without any home the store is looked for relative to the
   working directory, where it is never found, so lookups come back empty
   instead of failing while this namespace loads."
  [env-var default-subpath]
  (or (not-empty (System/getenv env-var))
      (str (fs/path (try (paths/home)
                         (catch clojure.lang.ExceptionInfo e
                           (if (paths/refusal? e) "" (throw e))))
                    default-subpath))))

(defn- pass-like
  "pass and passage: `<binary> show <path>` prints the secret (first line the
   password, `name: value` lines below). No decrypting search, so path lookup and
   existence read the on-disk store directly - fast and prompt-free."
  [nm binary dir ext]
  {:name nm :binary binary
   :password (fn [path] (first-line (run binary "show" path)))
   :field (fn [path field] (field-in (run binary "show" path) field))
   :candidates (fn [_term]
                 (->> (fs/glob dir (str "**." ext))
                      (map #(-> (fs/relativize dir %) str (str/replace (re-pattern (str "\\." ext "$")) "")))))
   :available? (fn [path] (fs/exists? (fs/path dir (str path "." ext))))})

(def pass (pass-like :pass "pass" (home-relative "PASSWORD_STORE_DIR" ".password-store") "gpg"))
(def passage (pass-like :passage "passage" (home-relative "PASSAGE_DIR" ".passage/store") "age"))

(def pasejo
  "pasejo (metio's age-based, team-oriented passage re-implementation): the first
   line via `--line 1` (like gopass --password), fields parsed from the full
   secret, and `secret list` for search and existence (no decrypt)."
  {:name :pasejo :binary "pasejo"
   :password (fn [path] (first-line (run "pasejo" "secret" "show" path "--line" "1")))
   :field (fn [path field] (field-in (run "pasejo" "secret" "show" path) field))
   :candidates (fn [_term] (str/split-lines (run "pasejo" "secret" "list")))
   :available? (fn [path]
                 (some #(= (str/trim %) path)
                       (str/split-lines (run "pasejo" "secret" "list"))))})

(def command-defaults
  "The :command provider's default templates (gopass), used when :secrets sets
   templates but not a specific one."
  {:password ["gopass" "show" "--password" "{path}"]
   :field ["gopass" "show" "{path}" "{field}"]
   :search ["gopass" "search" "{path}"]})

;; kept for older configs / tests that referred to it
(def defaults command-defaults)

(defn- command-template
  "The :command provider's template for key (:password, :field or
   :search): the one :secrets in env.edn names, else the default."
  [key]
  (get (config/value [:secrets] {}) key (get command-defaults key)))

(def command
  "The escape hatch: any CLI, driven by env.edn command templates with
   {path}/{field} substituted. Reads the templates from config on each call, so a
   config edit takes effect without a code change."
  {:name :command
   :binary nil ; resolved from the configured :password template's first word
   :password (fn [path] (apply run (resolve-command (command-template :password) {:path path})))
   :field (fn [path field] (apply run (resolve-command (command-template :field) {:path path :field field})))
   :candidates (fn [term] (str/split-lines (apply run (resolve-command (command-template :search) {:path term}))))
   :available? (fn [path] (not (str/blank? (apply run (resolve-command (command-template :search) {:path path})))))})

(defonce ^:private providers (atom {}))

(defn register-provider!
  "Registers a secrets provider - a map with :name and the fns :password, :field,
   :candidates (the store paths a search for a term may pick from) and
   :available? (and optionally :binary for the Prerequisites check). A provider
   may give :find-path (term -> one path) instead of :candidates; its answer is
   used only when it names the term as a whole path segment. A plugin adds a
   native backend the CLI-template model can not express."
  [provider]
  (swap! providers assoc (:name provider) provider))

(defn registered-providers
  "The names of every registered secrets provider, sorted."
  [] (sort (keys @providers)))

(doseq [p [gopass pass passage pasejo command]] (register-provider! p))

;; --- selection + public API ------------------------------------------------

(defn active-name
  "Pure: which provider a :secrets config selects - an explicit :provider, else
   :command when it carries bare templates (a legacy config), else :gopass."
  [secrets-config]
  (cond
    (:provider secrets-config) (:provider secrets-config)
    (:password secrets-config) :command
    :else :gopass))

(defonce ^:private warned-unknown (atom #{}))

(defn- active
  "The provider :secrets selects, falling back to gopass with one warning
   per name when the selected provider is not registered."
  []
  (let [name (active-name (config/value [:secrets] {}))]
    (or (get @providers name)
        ;; A configured provider that is not registered (a typo, or a plugin
        ;; that failed to load) would otherwise silently read from gopass -
        ;; wrong-store credentials with no signal. Warn once, then fall back.
        (do (when (and name (not (contains? @warned-unknown name)))
              (swap! warned-unknown conj name)
              (stdout/warn (format "secrets provider %s is not registered - falling back to gopass" name)))
            gopass))))

(defn command-name
  "The password-manager binary the books need installed - the active provider's
   :binary, or (only for the template-driven :command provider) the first word of
   its configured retrieval command."
  []
  (let [provider (active)]
    (if (= :command (:name provider))
      (or (:binary provider) (first (command-template :password)))
      (:binary provider))))

(defn password
  "The password for a secret path, or nil when it is absent or empty."
  [path]
  (not-empty ((:password (active)) path)))

(defn field
  "A named field of a secret (its login, an access token), or nil when absent."
  [path field-name]
  (when-let [f (:field (active))]
    (not-empty (f path field-name))))

(defn- search-term
  "A URL's host, since store paths name hosts and never contain a scheme or a
   port; any other term unchanged."
  [term]
  (or (when (str/includes? (str term) "://")
        (try (.getHost (java.net.URI. (str term))) (catch Exception _ nil)))
      term))

(defn choose-path
  "Pure over the provider's answers: the store path `provider` finds for
   `term`, or nil. Its :candidates go through best-match; a legacy :find-path
   answer is accepted only when it names the term as a whole path segment."
  [provider term]
  (cond
    (:candidates provider)
    (best-match term ((:candidates provider) term))

    (:find-path provider)
    (let [path (some-> ((:find-path provider) term) str str/trim not-empty)]
      (when (and path (matches-term? term path))
        path))))

(defn find-path
  "The secret path naming a search term (a hostname, or a URL, which searches
   for its host) as a whole path segment, or nil - so a book locates a secret
   without hard-coding its full path. The credentials found here are sent to
   that host, so a path that merely contains the term (api/data.example.com
   for a.example.com) never matches."
  [term]
  (let [term (search-term term)]
    (when-not (str/blank? (str term))
      (choose-path (active) term))))

(defn available?
  "Whether the secret exists - the prerequisites check."
  [path]
  (boolean ((:available? (active)) path)))
