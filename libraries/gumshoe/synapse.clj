;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns gumshoe.synapse
  "Evidence collection for a Matrix homeserver (Synapse). Probes the endpoints
   that decide whether federation and clients work: .well-known delegation on
   the server_name domain, the federation API and signing keys on the delegated
   host, the client API, health, and - when an admin token is given - the
   federation destinations Synapse is failing to reach, read page by page."
  (:require [gumshoe.concurrent :as concurrent]
            [gumshoe.http :as http]
            [gumshoe.stdout :as stdout]))

(def ^:private page-limit
  "How many destinations one page asks for."
  1000)

(def ^:private max-pages
  "The most pages one read follows: 50 000 destinations."
  50)

(def ^:private budget-ms
  "How long a read may go on asking for further pages. A page asked for within
   it still has its own fetch deadline."
  120000)

(defn- monotonic-ms
  []
  (quot (System/nanoTime) 1000000))

(defn- next-offset
  "The offset token names, or nil unless it is a non-negative integer past
   from. A token that does not advance would read the same pages forever."
  [token from]
  (let [offset (cond
                 (integer? token) token
                 (and (string? token) (re-matches #"[0-9]{1,18}" token)) (parse-long token))]
    (when (and offset (> offset from))
      offset)))

(defn- page-problem
  "Why the page read from an offset gives no destinations, or nil."
  [response from]
  (cond
    (not (:reachable response))
    (format "the page from %s was unreachable: %s" from (:error response))

    (not (http/ok? response))
    (format "the page from %s answered HTTP %s" from (:status response))

    (not (sequential? (-> response :json :destinations)))
    (format "the page from %s had no destinations list" from)))

(defn read-destinations
  "Reads every page of Synapse's federation destinations. fetch-page takes the
   offset to read from and returns a gumshoe.http response. A first page that
   gives no destinations is returned as it came. Otherwise the pages fold into
   one response with every row under :json :destinations and the number of
   pages under :pages. A read that stops before Synapse said it was finished
   keeps the rows it has, the token it did not follow as :json :next_token, and
   the reason as :incomplete. opts overrides :max-pages, :budget-ms and
   :now-ms, a monotonic clock in milliseconds."
  ([fetch-page] (read-destinations fetch-page {}))
  ([fetch-page opts]
   (let [{:keys [max-pages budget-ms now-ms]}
         (merge {:max-pages max-pages :budget-ms budget-ms :now-ms monotonic-ms} opts)
         started (now-ms)
         first-page (fetch-page 0)]
     (if (page-problem first-page 0)
       first-page
       (loop [page first-page
              from 0
              pages 1
              rows (vec (-> first-page :json :destinations))]
         (let [token (-> page :json :next_token)
               offset (next-offset token from)
               result {:reachable true
                       :status (:status first-page)
                       :pages pages
                       :json {:destinations rows :total (-> page :json :total)}}
               stopped (fn [reason]
                         (-> result
                             (assoc :incomplete reason)
                             (assoc-in [:json :next_token] token)))]
           (cond
             (nil? token) result
             (nil? offset) (stopped (format "next_token %s does not advance past %s" (pr-str token) from))
             (>= pages max-pages) (stopped (format "stopped after %s pages" pages))
             (>= (- (now-ms) started) budget-ms) (stopped (format "stopped after %s ms" (- (now-ms) started)))
             :else
             (let [following (fetch-page offset)]
               (if-let [problem (page-problem following offset)]
                 (stopped problem)
                 (recur following offset (inc pages) (into rows (-> following :json :destinations))))))))))))

(defn collect-evidence!
  "domain is the Matrix server_name; host is the delegated homeserver host.
   admin-token is optional and unlocks the federation destinations check."
  [{:keys [domain host admin-token]}]
  (stdout/print-section "🔍 Evidence (Matrix HTTP API)")
  (stdout/item :info (format "server_name %s, homeserver %s" domain host))
  (let [auth (when admin-token {"Authorization" (str "Bearer " admin-token)})
        [wk-server wk-client fed-version server-keys client-versions health destinations]
        (concurrent/all
         [#(http/fetch (str "https://" domain "/.well-known/matrix/server"))
          #(http/fetch (str "https://" domain "/.well-known/matrix/client"))
          #(http/fetch (str "https://" host "/_matrix/federation/v1/version"))
          #(http/fetch (str "https://" host "/_matrix/key/v2/server"))
          #(http/fetch (str "https://" host "/_matrix/client/versions"))
          #(http/fetch (str "https://" host "/health"))
          #(when admin-token
             (read-destinations
              (fn [from]
                (http/fetch (str "https://" host "/_synapse/admin/v1/federation/destinations?from=" from
                                 "&limit=" page-limit)
                            auth))))])]
    {:now (java.time.Instant/now)
     "domain" domain
     "host" host
     "admin?" (boolean admin-token)
     "wellknown-server" wk-server
     "wellknown-client" wk-client
     "federation-version" fed-version
     "server-keys" server-keys
     "client-versions" client-versions
     "health" health
     "destinations" destinations}))
