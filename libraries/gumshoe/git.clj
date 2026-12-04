;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns gumshoe.git
  "Checks and effects for a book that writes into a git checkout and commits
   what it wrote.

   A book that edits a checkout beside the casebook has to know three things
   before anything moves: that the directory is the repository it means
   (canonical-problems), that a push from it publishes only the book's own
   commit (ahead-problems), and that none of the files it is about to write
   already carry somebody's uncommitted work (collision-problems). The
   :git-pull and :git-commit-push effect types then put the pull and the
   commit into the plan the operator confirms, so --dry-run and the
   confirmation show them like any other effect.

   Collection is in one place: status, remote-url and ahead-count run git
   through gumshoe.shell, so a test scripts them with
   gumshoe.testing.commands. Every judgement is a pure function over their
   output. Each reader returns nil when git could not answer, which is never
   the same as an empty answer: a clean status is \"\", no dirty paths is [],
   and a caller that read nil as clean would stage over work it never saw."
  (:require [clojure.string :as str]
            [gumshoe.effect :as effect]
            [gumshoe.shell :as shell])
  (:import (java.io ByteArrayOutputStream)
           (java.nio.charset StandardCharsets)))

;; ---------------------------------------------------------------------------
;; collection - the only functions here that run git

(defn- git-output
  "The stdout of `git -C dir args…`, nil when dir is blank or git exited
   non-zero (not a repository, no such ref, git missing)."
  [dir & args]
  (when-not (str/blank? (str dir))
    (let [{:keys [exit out]} (apply shell/execute "git" "-C" (str dir) args)]
      (when (zero? exit) (str out)))))

(defn status
  "`git status --porcelain` (format v1) for the checkout at dir: \"\" for a
   clean checkout, nil when git could not answer."
  [dir]
  (git-output dir "status" "--porcelain"))

(defn remote-url
  "The URL the checkout at dir fetches remote from (\"origin\" when not
   given), trimmed; nil when the remote does not exist or git could not
   answer."
  ([dir] (remote-url dir "origin"))
  ([dir remote]
   (some-> (git-output dir "remote" "get-url" remote) str/trim not-empty)))

(defn ahead-count
  "How many commits the current branch of the checkout at dir holds that its
   upstream does not, read from local refs without a fetch. nil when no
   upstream is configured, HEAD is detached, dir is not a repository, or git
   could not answer - none of which says the checkout is not ahead."
  [dir]
  (some-> (git-output dir "rev-list" "--count" "@{upstream}..HEAD") str/trim parse-long))

;; ---------------------------------------------------------------------------
;; canonical repository - pure

(defn normalize-remote
  "A remote URL reduced to \"host/path\", so the forms git accepts for one
   repository compare equal: `git@host:org/repo.git` (scp style),
   `ssh://git@host:22/org/repo`, `https://user@host/org/repo.git/` and
   `git://host/org/repo` all become \"host/org/repo\". The scheme, the user
   and the port are dropped, the host is lower-cased, and a trailing `/` and
   `.git` are removed; the path keeps its case. nil for a blank value or one
   naming no host, such as a local path."
  [url]
  (let [u (str/trim (str url))]
    (when-not (str/blank? u)
      (let [[host path] (if-let [[_ rest] (re-matches #"(?i)[a-z][a-z0-9+.-]*://(.*)" u)]
                          (let [[authority path] (str/split rest #"/" 2)]
                            [(-> authority (str/replace #"^.*@" "") (str/replace #":\d*$" ""))
                             path])
                          (when-let [[_ host path] (re-matches #"(?:[^@/:]+@)?([^/:]+):(.+)" u)]
                            [host path]))
            path (some-> path (str/replace #"/+$" "") (str/replace #"\.git$" "") (str/replace #"^/+" ""))]
        (when-not (or (str/blank? host) (str/blank? path))
          (str (str/lower-case host) "/" path))))))

(defn same-repository?
  "Whether two remote URLs name the same repository after normalize-remote.
   False when either names none."
  [a b]
  (let [na (normalize-remote a)]
    (boolean (and na (= na (normalize-remote b))))))

(defn canonical-problems
  "Why the checkout at dir is not the repository expected names, as messages;
   [] when its remote is that repository. actual is what remote-url read, so
   nil - no such remote, or git could not answer - is itself a problem: a
   --dir pointing at an unrelated directory refuses instead of passing."
  [{:keys [label dir expected actual]}]
  (cond
    (nil? actual)
    [(format "could not read the remote of the %s checkout at %s - is it a clone of %s?"
             label dir expected)]

    (not (same-repository? expected actual))
    [(format "the %s checkout at %s is a clone of %s, not of %s - pass the right checkout"
             label dir actual expected)]

    :else []))

;; ---------------------------------------------------------------------------
;; ahead of upstream - pure

(defn ahead-problems
  "Why a push from the checkout at dir would publish more than the book's own
   commit, as messages; [] when it holds nothing its upstream lacks. ahead is
   what ahead-count read, so nil - no upstream, or git could not answer - is
   itself a problem: the push would go somewhere unknown, or carry commits
   nobody counted."
  [{:keys [label dir ahead]}]
  (cond
    (nil? ahead)
    [(format (str "could not tell whether the %s checkout at %s is ahead of its upstream"
                  " - check out a branch that tracks one")
             label dir)]

    (pos? ahead)
    [(format (str "the %s checkout at %s has %d commit(s) its upstream does not: a push would"
                  " publish them, and `git pull --ff-only` fails once the upstream has moved."
                  " Run `git pull --rebase && git push` there first")
             label dir ahead)]

    :else []))

;; ---------------------------------------------------------------------------
;; porcelain paths - pure

(def ^:private escapes
  {\a 7 \b 8 \t 9 \n 10 \v 11 \f 12 \r 13 \" 34 \\ 92})

(defn- read-quoted
  "Reads the C-style quoted path git writes from position i of s (the opening
   quote) and returns [path index-after-closing-quote], or nil when the quote
   never closes. Octal escapes are bytes, decoded together as UTF-8, so a
   non-ASCII name core.quotepath escaped reads back as itself."
  [^String s i]
  (let [out (ByteArrayOutputStream.)
        n (count s)
        write-str! (fn [^String x] (let [b (.getBytes x StandardCharsets/UTF_8)]
                                     (.write out b 0 (alength b))))]
    (loop [j (inc i)]
      (when (< j n)
        (let [c (.charAt s j)]
          (cond
            (= c \") [(String. (.toByteArray out) StandardCharsets/UTF_8) (inc j)]

            (and (= c \\) (< (inc j) n))
            (let [e (.charAt s (inc j))]
              (if-let [[_ digits] (re-find #"^([0-3][0-7]{2})" (subs s (inc j)))]
                (do (.write out (int (Long/parseLong digits 8))) (recur (+ j 4)))
                (do (if-let [b (escapes e)] (.write out (int b)) (write-str! (str e)))
                    (recur (+ j 2)))))

            :else (do (write-str! (str c)) (recur (inc j)))))))))

(defn unquote-path
  "A path as git status writes it, unquoted: a path in double quotes has its
   C-style escapes decoded (octal bytes as UTF-8), any other comes back as
   it is. nil for nil."
  [s]
  (when (string? s)
    (if (str/starts-with? s "\"")
      (or (first (read-quoted s 0)) s)
      s)))

(defn- split-rename
  "The two paths of a rename or copy line's path part, [from to], each
   unquoted. A quoted source ends at its closing quote; an unquoted one at
   the first \" -> \"."
  [p]
  (if (str/starts-with? p "\"")
    (when-let [[from after] (read-quoted p 0)]
      (when (str/starts-with? (subs p after) " -> ")
        [from (unquote-path (subs p (+ after 4)))]))
    (when-let [i (str/index-of p " -> ")]
      [(subs p 0 i) (unquote-path (subs p (+ i 4)))])))

(defn porcelain-entry
  "One `git status --porcelain` (v1) line as {:status \"XY\" :path p}, with
   :from the source path of a rename or copy, whose :path is the path that
   exists afterwards. Paths are unquoted. nil for a line too short to name a
   path."
  [line]
  (when (and (string? line) (>= (count line) 4))
    (let [xy (subs line 0 2)
          p (subs line 3)
          renamed? (some #{\R \C} xy)]
      (if-let [[from to] (when renamed? (split-rename p))]
        {:status xy :path to :from from}
        {:status xy :path (unquote-path p)}))))

(defn porcelain-path
  "The working-tree path one `git status --porcelain` (v1) line names: for a
   rename or copy the second, the one that exists afterwards. Unquoted. nil
   for a line too short to name a path."
  [line]
  (:path (porcelain-entry line)))

;; ---------------------------------------------------------------------------
;; dirty paths and collisions - pure

(defn dirty-paths
  "Every path `git status --porcelain` output reports as changed, distinct,
   in order: both paths of a rename or copy, since a commit of either would
   carry the other half. A directory git lists for its untracked content
   keeps its trailing `/`. [] for a clean status (\"\"); nil when the status
   could not be read (nil), never []."
  [status]
  (when (string? status)
    (->> (str/split-lines status)
         (remove str/blank?)
         (keep porcelain-entry)
         (mapcat (fn [{:keys [from path]}] (if from [from path] [path])))
         distinct
         vec)))

(defn- segments
  [path]
  (vec (remove str/blank? (str/split (str path) #"/"))))

(defn covers?
  "Whether two paths overlap by path segment: one is the other, or sits
   inside it. tenants/a covers tenants/a/values.yaml and the directory entry
   tenants/a/, never tenants/abc."
  [a b]
  (let [sa (segments a) sb (segments b)
        n (min (count sa) (count sb))]
    (and (pos? n) (= (subvec sa 0 n) (subvec sb 0 n)))))

(defn collisions
  "The dirty paths of status that overlap a path in writes, the paths a plan
   is about to write, by path segment (covers?). [] when none does; nil when
   the status could not be read, so the caller refuses instead of assuming
   none."
  [status writes]
  (when-let [dirty (dirty-paths status)]
    (vec (distinct (for [d dirty w writes :when (covers? d w)] d)))))

(defn collision-problems
  "Why a plan may not write writes into a checkout whose status is status,
   as messages; [] when it may. An unreadable status is itself a problem."
  [status writes]
  (let [cs (collisions status writes)]
    (cond
      (nil? cs)
      ["could not read git status in the checkout - refusing instead of staging over unknown changes"]

      (seq cs)
      [(format "these paths already carry uncommitted changes, so the commit would carry somebody else's work: %s"
               (str/join ", " (sort cs)))]

      :else [])))

;; ---------------------------------------------------------------------------
;; one call for a book's problems

(defn checkout-problems
  "Every reason the checkout at dir may not take a plan writing writes, as
   messages; [] when it may. Reads the remote (remote, \"origin\" when not
   given), the ahead count and the status once each, then judges them with
   canonical-problems (when expected, a remote URL, is given), ahead-problems
   and collision-problems."
  [{:keys [label dir expected remote writes] :or {remote "origin"}}]
  (let [label (or label "git")]
    (vec (concat
          (when expected
            (canonical-problems {:label label :dir dir :expected expected
                                 :actual (remote-url dir remote)}))
          (ahead-problems {:label label :dir dir :ahead (ahead-count dir)})
          (collision-problems (status dir) writes)))))

;; ---------------------------------------------------------------------------
;; effects

(defn pull-argv
  "The command a :git-pull effect runs: a fast-forward only, so a checkout
   whose branch diverged fails instead of merging."
  [dir]
  ["git" "-C" (str dir) "pull" "--ff-only"])

(defn commit-push-argvs
  "The commands a :git-commit-push effect runs, in order: stage the named
   paths, commit only those paths, push. `commit -- paths` leaves anything
   else already staged in the checkout out of the commit."
  [dir message paths]
  (let [dir (str dir) paths (mapv str paths)]
    [(into ["git" "-C" dir "add" "--"] paths)
     (into ["git" "-C" dir "commit" "-m" (str message) "--"] paths)
     ["git" "-C" dir "push"]]))

(defn- render
  [argv]
  (str/join " " (map shell/quote-token argv)))

(defn register-effect-types!
  "Registers :git-pull and :git-commit-push with gumshoe.effect. Loading this
   namespace calls it; calling it again registers the same handlers."
  []
  (effect/register-effect-type!
   :git-pull
   {:args ["checkout"]
    :destructive? false
    :touches (fn [_] [])
    :doc "Fast-forwards a checkout to its upstream, so a write lands on the current tip"
    :describe (fn [[dir]] (render (pull-argv dir)))
    :perform (fn [[dir]] (zero? (apply shell/run-attributed (pull-argv dir))))})
  (effect/register-effect-type!
   :git-commit-push
   {:args ["checkout" "commit message" "written paths"]
    :destructive? false
    :touches (fn [_] [])
    :doc "Commits the paths a plan wrote, and only those, and pushes them"
    :describe (fn [[dir message paths]]
                (str/join " && " (map render (commit-push-argvs dir message paths))))
    :perform (fn [[dir message paths]]
               ;; `add -A` or a commit without paths would carry whatever else
               ;; the operator has in this checkout into the push.
               (boolean
                (and (seq paths)
                     (every? #(zero? (apply shell/run-attributed %))
                             (commit-push-argvs dir message paths)))))}))

(register-effect-types!)
