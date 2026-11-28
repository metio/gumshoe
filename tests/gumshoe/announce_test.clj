;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns gumshoe.announce-test
  (:require [briko.http.fake :as fake]
            [cheshire.core :as json]
            [clojure.string]
            [clojure.test :refer [deftest is testing]]
            [gumshoe.announce :as announce]
            [gumshoe.secrets :as secrets]))

(deftest changelog-message-test
  (let [message (announce/changelog-message "kube.example.org" "Drain node worker-1" "@seb:example.org")]
    (is (= "kube.example.org: Drain node worker-1 by @seb:example.org" (:plain message)))
    (is (= "<code>kube.example.org</code>: Drain node worker-1 by @seb:example.org" (:html message)))))

(deftest webhook-payload-test
  (testing "Slack/Mattermost take {text}, Discord takes {content}"
    (is (= {:text "kube.example.org: drain by @seb"} (announce/webhook-payload :slack "kube.example.org" "drain" "@seb")))
    (is (= {:content "kube.example.org: drain by @seb"} (announce/webhook-payload :discord "kube.example.org" "drain" "@seb"))))
  (testing "an unknown/absent format defaults to the Slack shape"
    (is (= {:text "x: y by z"} (announce/webhook-payload nil "x" "y" "z")))))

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
      (is (= {"content" "sys: msg by a"} (json/parse-string (String. ^bytes body "UTF-8")))))))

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

(deftest the-matrix-token-travels-as-a-bearer-header-and-never-reaches-a-warning
  (with-redefs [secrets/field (constantly token)]
    (let [url "https://synapse.example.org/_matrix/client/r0/rooms/%21room:example.org/send/m.room.message"
          announcer {:type :matrix :homeserver "https://synapse.example.org" :room "%21room:example.org"}]
      (testing "a post the room takes"
        (let [transport (fake/transport [[[:post url] {:status 200}]])
              said (announced (assoc announcer :transport transport))
              [{:keys [headers body]}] (fake/calls transport)]
          (is (= "" said))
          (is (= (str "Bearer " token) (get headers "Authorization")))
          (is (= {"msgtype" "m.text" "body" "sys: msg by a"
                  "format" "org.matrix.custom.html" "formatted_body" "<code>sys</code>: msg by a"}
                 (json/parse-string (String. ^bytes body "UTF-8"))))))
      (doseq [[label response] {"a refused post" {:status 403 :body token}
                                "a timeout" (fake/timed-out)
                                "a failed connection" (fake/connect-failed)}]
        (testing label
          (let [said (announced (assoc announcer :transport (fake/transport [[[:post url] response]])))]
            (is (clojure.string/includes? said "matrix:"))
            (is (not (clojure.string/includes? said token)))))))))
