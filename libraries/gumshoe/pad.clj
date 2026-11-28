;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns gumshoe.pad
  "Rendering a scan's findings as Markdown and creating a HedgeDoc pad from them.
   These are the building blocks the built-in summary providers use (see
   gumshoe.summary) - the clipboard provider pastes the Markdown, the HedgeDoc
   provider posts it as a note."
  (:require [clojure.string :as str]
            [gumshoe.http :as http]))

(def ^:private severity-order {:critical 0 :warning 1 :info 2})
(def ^:private severity-icon {:critical "🔥" :warning "🔶" :info "💡"})

(defn findings->markdown
  "Pure: a Markdown document from a scan's findings, grouped by area (the
   detective that raised them, most-severe area first), ready to paste into a
   shared pad or a ticket."
  [title meta findings]
  (let [by-area (->> findings
                     (group-by :detective)
                     (sort-by (fn [[_ fs]] (apply min (map (comp severity-order :severity) fs)))))
        counts (frequencies (map :severity findings))
        subtitle (str/join " · " (remove str/blank? [(str (:cluster meta)) (str (:when meta))]))]
    (str/join
     "\n"
     (concat
      [(str "# " title) ""]
      (when (seq subtitle) [(str "_" subtitle "_") ""])
      (mapcat (fn [[area fs]]
                (concat
                 [(format "## %s (%d)" area (count fs))]
                 (for [{:keys [severity component summary hint]}
                       (sort-by (juxt (comp severity-order :severity) :component) fs)]
                   (str "- " (get severity-icon severity "•") " **" component "** — " summary
                        (when-not (str/blank? (str hint)) (str "  \n  _" hint "_"))))
                 [""]))
              by-area)
      [(format "**%d critical, %d warning, %d info**"
               (get counts :critical 0) (get counts :warning 0) (get counts :info 0))]))))

(defn create-note!
  "Creates a HedgeDoc note from Markdown and returns its URL, or nil. HedgeDoc's
   POST /new answers 302 to the new note, so the redirect is read rather than
   followed. The post goes through gumshoe.http, so briko.http's rules hold
   (https, or plain http to a loopback host only); opts takes :transport, a
   briko.http Transport carrying it instead of the JDK's client. Never throws,
   except inside gumshoe.offline/forbidding, where it refuses before it
   connects."
  ([hedgedoc-url markdown] (create-note! hedgedoc-url markdown {}))
  ([hedgedoc-url markdown {:keys [transport]}]
   (let [response (http/request :post (str hedgedoc-url "/new")
                                (cond-> {:headers {"Content-Type" "text/markdown"}
                                         :body markdown
                                         :max-redirects 0
                                         :keep-headers? true
                                         :timeout-ms 10000
                                         :deadline-ms 10000}
                                  transport (assoc :transport transport)))
         location (first (get-in response [:headers "location"]))]
     (when-not (str/blank? (str location))
       (if (str/starts-with? location "http") location (str hedgedoc-url location))))))
