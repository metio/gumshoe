;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns gumshoe.announce
  "Announcing operational changes - the first plugin seam. `announce-via` is a
   multimethod dispatched on an announcer's :type; the built-ins here are :matrix
   and :webhook (Slack/Discord/Mattermost-compatible). A plugin adds more by
   requiring this namespace and defmethod-ing its own type - an IRC or Mastodon
   announcer shipped as a separate git dep, loaded via env.edn :plugins - with no
   change to the core.

   env.edn configures which announcers are active, per environment, as one
   announcer map or a list of them - so one change can be announced to several
   places at once:

     :announce [{:type :matrix  :homeserver \"https://synapse.example.org\"
                                :room \"!room:example.org\" :token-secret \"matrix/bot\"
                                :as \"@ops:example.org\"}
                {:type :webhook :url \"https://hooks.slack.com/services/...\" :format :slack}]

   A Matrix :room is the room id as Matrix writes it; gumshoe percent-encodes
   it into the URL. One written already encoded (%21room:example.org) is
   decoded once first. Each announcement is an m.room.message sent with its
   own transaction id through the v3 client API, its formatted body
   HTML-escaped (briko.notify). A webhook's :format is :slack (the default),
   :discord or :mattermost; Slack's text escapes &, < and > so a message
   cannot form a link or an @channel mention, and Discord's allows no
   mentions.

   Both built-ins post through gumshoe.http, so briko.http's rules hold: https,
   or plain http to a loopback host only, no user info in the URL, and no
   header value - the Matrix token travels as an Authorization header - in
   any message it raises. An announcer map's :transport, a briko.http
   Transport, carries its post instead of the JDK's client; tests pass a
   briko.http.fake transport there.

   An announcement never blocks the change it describes: a failing announcer is a
   warning, never an error. An :announce that can not be read as announcers is
   the exception: it refuses the change before anything runs,
   since nobody chose to make the change unannounced."
  (:require [briko.notify :as notify]
            [clojure.string :as str]
            [gumshoe.config :as config]
            [gumshoe.http :as http]
            [gumshoe.offline :as offline]
            [gumshoe.secrets :as secrets]
            [gumshoe.stdout :as stdout]))

(defmulti announce-via
  "Posts one announcement through one configured announcer. Dispatches on the
   announcer config's :type. system is what changed (a cluster, a ceph host),
   data is the change context (:actor, :cluster, git info), message is the
   change itself."
  (fn [announcer _system _data _message] (:type announcer)))

(defmethod announce-via :default
  [announcer _system _data _message]
  (stdout/warn (format "unknown announcer type %s - install its plugin or fix :announce in env.edn"
                       (pr-str (:type announcer)))))

(defn register-announcer!
  "Registers an announcer type from data - the same as `(defmethod announce-via
   :type ...)` but callable from a plugin manifest. f is
   (fn [announcer system data message] ...)."
  [type f]
  (.addMethod ^clojure.lang.MultiFn announce-via type f))

;; --- built-in: matrix ------------------------------------------------------

(defn changelog-message
  "Pure: the changelog message for briko.notify: the system as code, then
   the message and the actor as text."
  [system message actor]
  [[:code (str system)] (str ": " message " by " actor)])

(def ^:private post-timeouts
  "How long an announcement post may take: 10 s to connect and in all."
  {:timeout-ms 10000 :deadline-ms 10000})

(defn- post!
  "Sends request, a briko.notify request map, through gumshoe.http with
   announcer's :transport, returning gumshoe.http/request's result, which
   never throws outside gumshoe.offline/forbidding."
  [announcer {:keys [method url headers body]}]
  (http/request method url (cond-> (assoc post-timeouts :headers headers :body body)
                             (:transport announcer) (assoc :transport (:transport announcer)))))

(defn room-id
  "Pure: the Matrix room id a configured :room names, or nil when it names
   none. A room id written percent-encoded, as gumshoe once asked for
   (%21room:example.org), is decoded once; anything that does not then
   start with ! is no room id."
  [room]
  (let [room (str/trim (str room))
        decoded (if (str/starts-with? room "%21")
                  (try (java.net.URLDecoder/decode (str/replace room "+" "%2B") "UTF-8")
                       (catch IllegalArgumentException _ nil))
                  room)]
    (when (and decoded (str/starts-with? decoded "!")) decoded)))

(defn matrix-request
  "Pure: the briko.notify request that sends the changelog message to the
   room, or {:problem \"..\"} when the configuration cannot name one."
  [{:keys [homeserver room]} token txn-id system message actor]
  (if-let [id (room-id room)]
    (try
      (notify/matrix-send-request homeserver id txn-id
                                  (notify/matrix (changelog-message system message actor))
                                  {:token token})
      (catch clojure.lang.ExceptionInfo e
        (if (notify/refusal? e)
          {:problem (ex-message e)}
          (throw e))))
    {:problem (format "%s is not a room id - write it as !opaque:server" (pr-str room))}))

(defmethod announce-via :matrix
  [announcer system {:keys [actor]} message]
  (let [homeserver (:homeserver announcer)
        room (:room announcer)
        token (secrets/field (:token-secret announcer "matrix/announcement-bot") "access-token")]
    (cond
      (str/blank? (str homeserver)) (stdout/warn "matrix: no :homeserver configured - skipping")
      (str/blank? (str token)) (stdout/warn "matrix: no changelog token - skipping")
      (str/blank? (str room)) (stdout/warn "matrix: no :room configured - skipping")
      :else
      (let [request (matrix-request announcer token (str "gumshoe-" (random-uuid))
                                    system message (:as announcer actor))]
        (if-let [problem (:problem request)]
          (stdout/warn "matrix: could not announce:" problem)
          (let [response (post! announcer request)]
            (cond
              (not (:reachable response))
              (stdout/warn "matrix: could not reach the changelog room:" (:error response))
              (not= 200 (:status response))
              (stdout/warn "matrix: could not post, status" (:status response)))))))))

;; --- built-in: webhook (Slack / Discord / Mattermost incoming webhooks) -----

(def ^:private webhook-services
  {:slack :slack :discord :discord :mattermost :mattermost})

(defn webhook-payload
  "Pure: the JSON body for an incoming webhook, built by briko.notify for
   webhook-format: :slack (also for nil or anything unknown), :discord or
   :mattermost."
  [webhook-format system message actor]
  (notify/payload (get webhook-services webhook-format :slack)
                  (str system ": " message " by " actor)))

(defmethod announce-via :webhook
  [announcer system {:keys [actor]} message]
  (if-let [url (:url announcer)]
    (let [response (post! announcer (notify/webhook-request url (webhook-payload (:format announcer) system message actor)))]
      (cond
        (not (:reachable response)) (stdout/warn "webhook: could not post:" (:error response))
        ;; Slack answers 200, Discord 204: any 2xx took the post
        (not (http/ok? response)) (stdout/warn "webhook: could not post, status" (:status response))))
    (stdout/warn "webhook: no :url configured - skipping")))

;; --- fan-out ---------------------------------------------------------------

(defn announcers-of
  "Pure: the announcers an :announce value configures, as
   {:announcers [..]} or {:problem \"..\"}. An absent or empty :announce
   configures none. One announcer map and a list of them are both supported. Anything
   else - a keyword, a boolean, a list holding something other than an
   announcer map with a keyword :type - is a problem, named so the operator
   can fix env.edn."
  [announce]
  (let [announcer? #(and (map? %) (keyword? (:type %)))]
    (cond
      (nil? announce) {:announcers []}
      (announcer? announce) {:announcers [announce]}
      (and (or (sequential? announce) (set? announce)) (every? announcer? announce))
      {:announcers (vec announce)}
      :else
      {:problem (format ":announce in env.edn is an announcer map with a keyword :type, or a list of them, such as {:type :webhook :url \"https://..\"}, not %s"
                        (pr-str announce))})))

(defn announce!
  "Announces a change through every announcer configured for the current
   environment. A failing announcer is warned about, never fatal - during an
   incident the changelog itself may be down.

   An :announce that can not be read as announcers throws instead, before
   any announcer runs. The operator asked for changes to be announced, and
   carrying on would make this change unannounced without anybody having
   chosen that; the change runs after the announcement, so it is refused and
   nothing is changed."
  [system {:keys [cluster] :as data} message]
  (let [{:keys [announcers problem]}
        (announcers-of (config/env-value {:kubernetes-cluster cluster} [:announce]))]
    (cond
      problem
      (throw (ex-info (str problem " - fix it, or remove it to run without announcements; nothing was changed")
                      {:announce-problem problem}))

      (empty? announcers)
      (stdout/warn "no announcers configured (:announce in env.edn) - skipping the announcement")

      :else
      (doseq [announcer announcers]
        (try
          (announce-via announcer system data message)
          (catch Exception e
            (when (offline/forbidden? e) (throw e))
            (stdout/warn "announcer failed:" (ex-message e))))))))
