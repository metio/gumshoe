;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns runbooks.grafana.export-dashboard
  "Exports a single dashboard as JSON via Grafana's app-platform API. The
   dashboard model goes to stdout, so it pipes and redirects cleanly."
  (:require [briko.json :as briko-json]
            [gumshoe.grafana :as grafana]
            [gumshoe.inputs :as inputs]
            [gumshoe.interact :as interact]
            [gumshoe.runbook :as runbook]
            [gumshoe.secrets :as secrets]
            [gumshoe.shell :as shell]
            [gumshoe.stdout :as stdout]))

(def options
  {:folder {:desc "The folder containing the dashboard - interactive selection when omitted"
            :alias :f
            :coerce :string}
   :dashboard {:desc "The dashboard to export - interactive selection when omitted"
               :alias :d
               :coerce :string}
   :grafana {:desc "The Grafana base URL (e.g. https://grafana.example.org); defaults to env.edn :grafana :url"
             :alias :g
             :default (inputs/env-default [:grafana :url])
             :coerce :string}
   :namespace {:desc "The Grafana org namespace ('default' is org 1)"
               :alias :n
               :default "default"
               :coerce :string}
   :token {:desc "The Grafana service account token - resolved via gopass when omitted"
           :alias :t
           :coerce :string}})

(def prerequisites
  {:installed-tools ["fzf"]})

(defn- resolve-token
  "The Grafana token: the one given, else the password of the secret found
   for base-url, else nil."
  [base-url provided]
  (or provided
      (when-let [secret (secrets/find-path base-url)]
        (secrets/password secret))))

(defn- export-dashboard
  "Prints the spec of the dashboard the operator picks, a folder first and
   then a dashboard in it, as pretty JSON. false with an error when there is
   no token, the token cannot list folders, nothing is picked or the
   dashboard cannot be fetched."
  [opts _ctx]
  (let [base-url (:grafana opts)
        namespace (:namespace opts)
        token (resolve-token base-url (:token opts))]
    (cond
      (empty? token)
      (do (stdout/error "no Grafana token given and none found in gopass, use --token") false)

      (not (grafana/logged-in? base-url token namespace))
      (do (stdout/error (format "cannot list folders on %s - is the token valid?" base-url)) false)

      :else
      (let [all-folders (grafana/folders base-url token namespace)
            folder-title (interact/choose-one "Folder" (grafana/titles all-folders) (:folder opts))
            folder (grafana/find-by-title all-folders folder-title)]
        (if (nil? folder)
          (do (stdout/error "no folder selected") false)
          (let [candidates (grafana/in-folder (grafana/dashboards base-url token namespace)
                                              (grafana/uid-of folder))
                dashboard-title (interact/choose-one "Dashboard" (grafana/titles candidates) (:dashboard opts))
                dashboard (grafana/find-by-title candidates dashboard-title)]
            (if (nil? dashboard)
              (do (stdout/error "no dashboard selected") false)
              (let [resource (grafana/dashboard base-url token namespace (grafana/uid-of dashboard))]
                (if (nil? resource)
                  (do (stdout/error (format "could not fetch dashboard %s" (grafana/uid-of dashboard))) false)
                  (do (println (briko-json/write-string (:spec resource) {:pretty? true}))
                      (stdout/ok (format "dashboard '%s' exported" dashboard-title))
                      true))))))))))

(runbook/execute!
 {:description "Exports a single dashboard as JSON via Grafana's app-platform API"
  :options options
  :prerequisites prerequisites
  :announce? false
  :action export-dashboard})
