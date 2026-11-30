;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns gumshoe.local-port-permission-test
  (:require [briko.net.fake :as net-fake]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [gumshoe.kubectl :as kubectl]))

(deftest bind-failures-are-told-apart-by-their-message
  (is (= :in-use (kubectl/bind-failure 8080 "Address already in use")))
  (is (= :in-use (kubectl/bind-failure 80 "Address already in use (Bind failed)")))
  (is (= :in-use (kubectl/bind-failure 8080 "Address in use")) "babashka's native image words it so")
  (is (= :permission-denied (kubectl/bind-failure 80 "Permission denied")))
  (is (= :permission-denied (kubectl/bind-failure 8080 "Permission denied")))
  (testing "a message naming neither cause"
    (is (= :permission-denied (kubectl/bind-failure 443 "Bind failed")) "below 1024 it is the privilege")
    (is (= :other (kubectl/bind-failure 18080 "Cannot assign requested address")))))

(defn- problem
  "What local-port-problem says of port with the loopback scripted by
  `script` (briko.net.fake/ports)."
  [port script]
  (kubectl/local-port-problem port {:ports (net-fake/ports script)}))

(deftest a-privileged-port-is-reported-as-denied
  (let [p (problem 80 {:denied #{80}})]
    (is (str/starts-with? p "permission denied for port 80"))
    (is (not (str/includes? p "already in use")))))

(deftest a-held-port-is-reported-as-in-use
  (is (= "local port 18080 is already in use - pick another with --port"
         (problem 18080 {:held #{18080}}))
      "bound without accepting: only the bind sees it")
  (is (= "local port 18080 is already in use - pick another with --port"
         (problem 18080 {:listening #{18080}}))))

(deftest another-bind-failure-is-named-by-its-cause
  (is (= "local port 18080 could not be checked: scripted bind failure"
         (problem 18080 {:failing #{18080}}))))

(deftest a-free-port-passes-and-the-probe-is-bounded
  (let [ports (net-fake/ports {:free [40001]})
        port (kubectl/free-local-port {:ports ports})]
    (is (= 40001 port))
    (is (nil? (kubectl/local-port-problem port {:ports ports})))
    (is (= [{:op :free-port :address "127.0.0.1"}
            {:op :accepts? :address "127.0.0.1" :port 40001 :timeout-ms 1000}
            {:op :bind :address "127.0.0.1" :port 40001}]
           (net-fake/calls ports)))))

(deftest a-real-bind-of-a-free-port-passes
  (let [port (kubectl/free-local-port)]
    (is (nil? (kubectl/local-port-problem port)))))
