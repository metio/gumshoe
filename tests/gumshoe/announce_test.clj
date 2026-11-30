;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns gumshoe.announce-test
  (:require [briko.http.fake :as fake]
            [briko.json :as json]
            [briko.notify :as notify]
            [clojure.string]
            [clojure.test :refer [deftest is testing]]
            [gumshoe.announce :as announce]
            [gumshoe.secrets :as secrets]))

(deftest changelog-message-test
  (let [message (announce/changelog-message "kube.example.org" "Drain node worker-1" "@seb:example.org")]
    (is (= "kube.example.org: Drain node worker-1 by @seb:example.org" (notify/plain message)))
    (is (= "<code>kube.example.org</code>: Drain node worker-1 by @seb:example.org" (notify/html message)))))

(deftest webhook-payload-test
  (testing "Slack and Mattermost take {text}, Discord takes {content} and mentions nobody"
    (is (= {"text" "kube.example.org: drain by @seb"} (announce/webhook-payload :slack "kube.example.org" "drain" "@seb")))
    (is (= {"text" "kube.example.org: drain by @seb"} (announce/webhook-payload :mattermost "kube.example.org" "drain" "@seb")))
    (is (= {"content" "kube.example.org: drain by @seb" "allowed_mentions" {"parse" []}}
           (announce/webhook-payload :discord "kube.example.org" "drain" "@seb"))))
  (testing "an unknown/absent format defaults to the Slack shape"
    (is (= {"text" "x: y by z"} (announce/webhook-payload nil "x" "y" "z"))))
  (testing "Slack's text cannot form a link or a mention"
    (is (= {"text" "x: &lt;!channel&gt; &amp; &lt;https://evil|go&gt; by z"}
           (announce/webhook-payload :slack "x" "<!channel> & <https://evil|go>" "z")))))

(deftest unknown-announcer-type-test
  (testing "an unknown announcer type is warned about, never a crash"
    (let [err (java.io.StringWriter.)]
      (binding [*err* err]
        (is (nil? (announce/announce-via {:type :carrier-pigeon} "sys" {:actor "@a"} "msg"))))
      (is (clojure.string/includes? (str err) "unknown announcer type")))))

(deftest no-announcers-configured-test
  (testing "with nothing configured, a change is not announced - a warning, not a failure"
    (let [err (java.io.StringWriter.)]
      (binding [*err* err]
        (announce/announce! "kube.example.org" {:cluster "kube.nowhere"} "some change"))
      (is (clojure.string/includes? (str err) "no announcers configured")))))

(defn- announced
  "What stderr and stdout said while announcer announced a change."
  [announcer]
  (let [err (java.io.StringWriter.)]
    (binding [*err* err *out* err]
      (announce/announce-via announcer "sys" {:actor "a"} "msg"))
    (str err)))

(deftest a-webhook-that-refuses-the-post-is-warned-about
  (doseq [[status warns?] [[404 true] [500 true] [200 false] [204 false]]]
    (let [transport (fake/transport [[[:post "https://hooks.example.org/x"] {:status status}]])
          said (announced {:type :webhook :url "https://hooks.example.org/x" :transport transport})]
      (is (= 1 (count (fake/calls transport))) "the post went through the transport")
      (is (= warns? (clojure.string/includes? said "webhook")) (str "status " status)))))

(deftest a-webhook-posts-its-payload-as-json
  (let [transport (fake/transport [[[:post "https://hooks.example.org/x"] {:status 204}]])]
    (announced {:type :webhook :url "https://hooks.example.org/x" :format :discord :transport transport})
    (let [[{:keys [headers body]}] (fake/calls transport)]
      (is (= "application/json" (get headers "Content-Type")))
      (is (= {"content" "sys: msg by a" "allowed_mentions" {"parse" []}} (json/parse-string (String. ^bytes body "UTF-8")))))))

(deftest a-webhook-that-cannot-be-reached-is-warned-about
  (let [transport (fake/transport [[[:post "https://hooks.example.org/x"] (fake/connect-failed)]])]
    (is (clojure.string/includes?
         (announced {:type :webhook :url "https://hooks.example.org/x" :transport transport})
         "webhook: could not post"))))

(deftest a-plain-http-webhook-off-loopback-is-refused-before-it-posts
  (let [transport (fake/transport [[(constantly true) {:status 200}]])]
    (is (clojure.string/includes?
         (announced {:type :webhook :url "http://hooks.example.org/x" :transport transport})
         "webhook: could not post"))
    (is (= [] (fake/calls transport)))))

(def ^:private token
  "A Matrix access token for the tests, never a real one."
  "syt_test_token_0123456789")

(def ^:private send-prefix
  "The v3 send URL of the room !room:example.org, up to its transaction id."
  "https://synapse.example.org/_matrix/client/v3/rooms/%21room%3Aexample.org/send/m.room.message/")

(defn- to-the-room
  "A matcher for a PUT of an event into !room:example.org."
  []
  [:put #(clojure.string/starts-with? % send-prefix)])

(deftest the-matrix-token-travels-as-a-bearer-header-and-never-reaches-a-warning
  (with-redefs [secrets/field (constantly token)]
    (let [announcer {:type :matrix :homeserver "https://synapse.example.org" :room "!room:example.org"}]
      (testing "a post the room takes"
        (let [transport (fake/transport [[(to-the-room) {:status 200}]])
              said (announced (assoc announcer :transport transport))
              [{:keys [headers body]}] (fake/calls transport)]
          (is (= "" said))
          (is (= (str "Bearer " token) (get headers "Authorization")))
          (is (= {"msgtype" "m.text" "body" "sys: msg by a" "m.mentions" {}
                  "format" "org.matrix.custom.html" "formatted_body" "<code>sys</code>: msg by a"}
                 (json/parse-string (String. ^bytes body "UTF-8"))))))
      (doseq [[label response] {"a refused post" {:status 403 :body token}
                                "a timeout" (fake/timed-out)
                                "a failed connection" (fake/connect-failed)}]
        (testing label
          (let [said (announced (assoc announcer :transport (fake/transport [[(to-the-room) response]])))]
            (is (clojure.string/includes? said "matrix:"))
            (is (not (clojure.string/includes? said token)))))))))

(defn- matrix-call
  "The one hop announcing message to the Matrix room makes, for announcer."
  [announcer message]
  (with-redefs [secrets/field (constantly token)]
    (let [transport (fake/transport [] {:unmatched {:status 200}})]
      (binding [*err* (java.io.StringWriter.) *out* (java.io.StringWriter.)]
        (announce/announce-via (merge {:type :matrix :homeserver "https://synapse.example.org"
                                       :transport transport}
                                      announcer)
                               "<b>kube</b>" {:actor "<i>ops</i>"} message))
      (first (fake/calls transport)))))

(deftest the-matrix-formatted-body-escapes-html
  (let [{:keys [body]} (matrix-call {:room "!room:example.org"} "drain <script>alert(1)</script> & \"go\"")
        content (json/parse-string (String. ^bytes body "UTF-8"))]
    (is (= "<code>&lt;b&gt;kube&lt;/b&gt;</code>: drain &lt;script&gt;alert(1)&lt;/script&gt; &amp; &quot;go&quot; by &lt;i&gt;ops&lt;/i&gt;"
           (get content "formatted_body")))
    (is (= "<b>kube</b>: drain <script>alert(1)</script> & \"go\" by <i>ops</i>" (get content "body"))
        "the plain body keeps the text as it is")))

(deftest the-matrix-room-id-is-percent-encoded-in-the-path
  (let [{:keys [method url]} (matrix-call {:room "!room:example.org"} "msg")]
    (is (= :put method))
    (is (clojure.string/starts-with? url send-prefix))
    (is (re-matches #"[A-Za-z0-9._~%-]+" (subs url (count send-prefix))) "the transaction id is one path segment"))
  (testing "a room id written already encoded, as gumshoe once asked, is decoded once"
    (is (clojure.string/starts-with? (:url (matrix-call {:room "%21room:example.org"} "msg")) send-prefix)))
  (testing "a room id that would leave its path segment cannot"
    (let [{:keys [url]} (matrix-call {:room "!room/../../admin?x=1#y"} "msg")]
      (is (clojure.string/includes? url "/rooms/%21room%2F..%2F..%2Fadmin%3Fx%3D1%23y/send/")))))

(deftest every-matrix-announcement-has-its-own-transaction
  (let [a (:url (matrix-call {:room "!room:example.org"} "one"))
        b (:url (matrix-call {:room "!room:example.org"} "two"))]
    (is (not= a b))))

(deftest a-room-that-is-no-room-id-is-warned-about-and-not-posted
  (with-redefs [secrets/field (constantly token)]
    (doseq [room ["#ops:example.org" "room:example.org" "%23ops:example.org" "%zz"]]
      (let [transport (fake/transport [] {:unmatched {:status 200}})
            said (announced {:type :matrix :homeserver "https://synapse.example.org" :room room :transport transport})]
        (is (clojure.string/includes? said "matrix: could not announce") room)
        (is (= [] (fake/calls transport)) room)))))

(deftest room-id-test
  (is (= "!room:example.org" (announce/room-id "!room:example.org")))
  (is (= "!room:example.org" (announce/room-id "%21room:example.org")))
  (is (= "!room:example.org" (announce/room-id "%21room%3Aexample.org")))
  (is (= "!a+b" (announce/room-id "%21a+b")) "a plus stays a plus")
  (is (nil? (announce/room-id "#alias:example.org")))
  (is (nil? (announce/room-id "%21%zz")) "a malformed escape names no room"))
