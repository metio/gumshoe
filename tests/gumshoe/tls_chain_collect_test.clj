;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns gumshoe.tls-chain-collect-test
  "Reads chains with the real openssl s_client from TLS servers this process
   runs on 127.0.0.1. No test here reaches any other host."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [gumshoe.detective :as detective]
            [gumshoe.detectives.tls-chain :as tls-detectives]
            [gumshoe.reads.result :as result]
            [gumshoe.tls-chain :as tls-chain]
            [gumshoe.tls-fixtures :as fx]))

(def ^:dynamic *dir* nil)

(use-fixtures :once
  (fn [run]
    (fx/with-dir
      (fn [dir]
        (fx/root! dir "root-p384" [:ec "P-384"])
        (fx/issue! dir "inter-p256" [:ec "P-256"] "root-p384" true)
        (fx/issue! dir "localhost" [:ec "P-256"] "inter-p256" false)
        (binding [*dir* dir] (run))))))

(defn- with-server
  [server f]
  (try (f (:port server)) (finally ((:close server)))))

(defn- read-port
  [port timeout-ms]
  (tls-chain/read-endpoint! (assoc (tls-chain/parse-endpoint (str "127.0.0.1:" port)) :servername "localhost") timeout-ms))

(deftest a-served-chain-is-read-with-keys-protocol-and-group
  (with-server (fx/tls-server! *dir* "localhost" "inter-p256")
    (fn [port]
      (let [r (read-port port 10000)]
        (is (result/present? r) (pr-str (:reason r)))
        (is (= ["CN=localhost" "CN=inter-p256"] (map :subject (:items r))))
        (is (= ["P-256" "P-256"] (map #(get-in % [:key :curve]) (:items r))))
        (is (= ["P-256" "P-384"] (map #(get-in % [:issuer-key :curve]) (:items r)))
            "the unserved root's key is read from the intermediate's signature")
        (is (re-matches #"TLSv1\.[23]" (str (:protocol r))))
        (is (string? (:group r)) "openssl reports the key-exchange group")
        (is (boolean? (:hybrid-offered? r)))
        (testing "the detectives judge what was collected"
          (let [ev {:now (java.time.Instant/now)
                    "endpoints" (tls-chain/endpoints-evidence [r])
                    "key-exchange" (tls-chain/key-exchange-evidence [r])}
                fs (detective/run-detectives tls-detectives/detectives ev)]
            (is (= [["CN=inter-p256" true]]
                   (map (juxt :ca :served) (filter :ca fs))))
            (is (some #(= "server key on ECDSA P-256: CN=localhost" (:summary %)) fs))
            (is (some #(str/includes? (:summary %) "expires in 0 days") fs) "a one-day certificate is in the window")))))))

(deftest a-port-that-does-not-speak-tls-is-unread
  (with-server (fx/plain-server!)
    (fn [port]
      (let [r (read-port port 10000)]
        (is (result/unread? r))
        (is (re-find #"^(the TLS handshake failed|could not connect|the server sent no certificate)" (:reason r))
            (:reason r))))))

(deftest a-port-nothing-listens-on-is-unread
  (let [r (read-port (fx/closed-port) 10000)]
    (is (result/unread? r))
    (is (str/starts-with? (:reason r) "could not connect") (:reason r))))

(deftest a-server-that-never-answers-is-unread-at-the-deadline
  (with-server (fx/silent-server!)
    (fn [port]
      (let [started (System/nanoTime)
            r (read-port port 1500)]
        (is (result/unread? r))
        (is (= "no answer before the deadline" (:reason r)))
        (is (< (/ (- (System/nanoTime) started) 1e9) 10) "the deadline bounds the read")))))

(deftest collect-evidence-reads-every-endpoint-and-names-a-bad-one
  (with-server (fx/tls-server! *dir* "localhost" "inter-p256")
    (fn [port]
      (let [ev (tls-chain/collect-evidence! {:endpoints [(str "127.0.0.1:" port) "not an endpoint"] :timeout-ms 10000})
            readings (:items (get ev "endpoints"))]
        (is (instance? java.time.Instant (:now ev)))
        (is (result/present? (get ev "endpoints")))
        (is (= [:present :unread] (map :state readings)))
        (is (str/starts-with? (:reason (second readings)) "not an endpoint"))))))
