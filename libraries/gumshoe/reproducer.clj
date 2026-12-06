;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns gumshoe.reproducer
  "A reproducer is the exact sequence of CLI calls a read-only book made,
   written to a throwaway shell script so the operator can regenerate the same
   data by hand - or hand it to someone else. gumshoe prints the script's
   path. Its contents also go to the clipboard (wl-copy on Wayland, xclip/xsel
   on X11, pbcopy on macOS), but only when env.edn opts in with
   `:reproducer {:clipboard true}`: clipboard managers keep a history, and
   other applications read the clipboard."
  (:require [clojure.string :as str]
            [gumshoe.clipboard :as clipboard]
            [gumshoe.config :as config]
            [gumshoe.shell :as shell]
            [gumshoe.stdout :as stdout]))

(defn script-content
  "Pure rendering of the reproducer script from a description and commands."
  [description commands]
  (str "#!/usr/bin/env sh\n"
       "# Reproducer for: " description "\n"
       "# The exact CLI calls behind the report you just saw - review before running.\n\n"
       (shell/replay-preamble)
       (str/join "\n" commands)
       "\n"))

(def clipboard-setting
  "Where env.edn opts in to copying a reproducer to the clipboard: top-level
   `:reproducer {:clipboard true}`. Read with config/value, never per
   environment, because the clipboard belongs to the operator's machine,
   whichever cluster a run points at."
  [:reproducer :clipboard])

(defn clipboard?
  "Pure: whether a reproducer goes to the clipboard for an env.edn setting -
   only for exactly true. An absent, misspelt or mistyped value keeps the
   script off the clipboard, so a mistake never widens where it travels."
  [setting]
  (true? setting))

(defn- write-script!
  [description commands]
  (let [file (java.io.File/createTempFile "bookstore-reproducer-" ".sh")]
    (spit file (script-content description commands))
    (str file)))

(defn offer!
  "Writes a reproducer for the commands run so far and points the operator at
   it, copying its contents to the clipboard when env.edn opts in (see
   clipboard?) and a clipboard tool is installed. Never throws -
   a reproducer is a convenience, never a reason for a book to fail."
  [description]
  (try
    (let [commands (shell/recording)]
      (when (seq commands)
        (let [content (script-content description commands)
              path (write-script! description commands)]
          (stdout/print-section-marker)
          (stdout/err-println (format "📋 Reproducer: %d commands saved to %s" (count commands) path))
          ;; put the script's contents on the clipboard, not a `sh <tmpfile>`
          ;; invocation - the contents are self-contained and paste anywhere
          ;; (an editor, a pad, a colleague's chat), while the temp file may be
          ;; cleaned up from under you.
          (if-let [tool (when (clipboard? (config/value clipboard-setting))
                          (clipboard/copy! content))]
            (stdout/err-println (format "   its commands are on your clipboard (%s) - paste to review or share, or run: sh %s"
                                        tool path))
            (stdout/err-println (format "   run it with: sh %s" path))))))
    (catch Exception _ nil)))
