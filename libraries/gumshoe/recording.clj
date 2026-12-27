;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns gumshoe.recording
  "Every run of a book leaves a timestamped record under recordings/ (which is
   gitignored): the input variables it was given, the selections the operator
   made, the exact CLI calls, and the outcome. This is the audit trail for
   'what happened, with what inputs' - especially for changes.

   Secret-looking option values never touch disk: they are redacted here."
  (:require [babashka.fs :as fs]
            [briko.fs :as bfs]
            [clojure.string :as str]
            [gumshoe.interact :as interact]
            [gumshoe.render :as render]
            [gumshoe.shell :as shell]))

(def base-directory "recordings")

(defn- timestamp
  []
  (.format (java.time.LocalDateTime/now)
           (java.time.format.DateTimeFormatter/ofPattern "yyyyMMdd-HHmmss")))

(defn book-slug
  "A recording sub-path from a book's file path, robust to absolute paths:
   .../runbooks/x/y.clj or y.edn -> x/y."
  [book-file]
  (if-let [m (re-find #"(?:runbooks|playbooks|firebooks)/(.+?)\.(?:clj|edn)$" (str book-file))]
    (second m)
    (-> (str book-file) (str/replace #"\.(?:clj|edn)$" "") (str/replace #".*/" ""))))

(defn secret-key?
  [k]
  (boolean (re-find #"token|password|secret" (str/lower-case (name k)))))

(defn redact
  "Replaces secret-looking option values so nothing sensitive is written."
  [opts]
  (reduce-kv (fn [m k v] (assoc m k (if (secret-key? k) "<redacted>" v)))
             {}
             opts))

(def ^:private max-claims
  "How many directory names one run tries before it gives up its recording."
  100)

(defn- claim-directory!
  "Creates and returns the first of parent/stamp, parent/stamp-2,
   parent/stamp-3, ... that does not exist yet. The create fails on an existing
   directory, so runs that save within the same second never share one. Throws
   when all max-claims names are taken."
  [parent stamp]
  (fs/create-dirs parent)
  (loop [n 1]
    (or (try
          (fs/create-dir (fs/path parent (if (= 1 n) stamp (str stamp "-" n))))
          (catch java.nio.file.FileAlreadyExistsException e
            (when (>= n max-claims) (throw e))))
        (recur (inc n)))))

(defn save!
  "Writes the recording directory for one run and returns its path. Never
   throws - a failed recording must not fail the book. meta.edn names the
   changes the run skipped as already done under :skipped. Each file is
   written by briko.fs/atomic-write!, so a recording file holds a whole
   write or none. Each run gets its own directory: the first run in a second
   is named by the timestamp, a later one in that second by the timestamp with
   -2, -3 and so on. The .edn files are written by gumshoe.render/edn-pretty,
   so they read back with gumshoe.render/edn-readers whatever the run put in
   them."
  [{:keys [book-file description opts outcome meta skipped]}]
  (try
    (let [dir (claim-directory! (fs/path base-directory (book-slug book-file)) (timestamp))]
      (bfs/atomic-write! (str (fs/path dir "meta.edn"))
            (render/edn-pretty (merge {:book (book-slug book-file)
                                                 :description description
                                                 :outcome outcome}
                                                (when (seq skipped) {:skipped (vec skipped)})
                                                meta)))
      (bfs/atomic-write! (str (fs/path dir "input.edn"))
            (render/edn-pretty (redact opts)))
      (bfs/atomic-write! (str (fs/path dir "selections.edn"))
            (render/edn-pretty (interact/recorded-selections)))
      (bfs/atomic-write! (str (fs/path dir "commands.sh"))
            (str "#!/usr/bin/env sh\n"
                 "# CLI calls made by this run - review before replaying.\n\n"
                 (shell/replay-preamble)
                 (str/join "\n" (shell/recording))
                 "\n"))
      (str dir))
    (catch Exception _ nil)))
