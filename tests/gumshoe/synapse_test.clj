;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns gumshoe.synapse-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [gumshoe.http :as http]
            [gumshoe.synapse :as synapse]))

(defn- page
  "A 2xx destinations answer listing names, with next-token unless it is nil."
  [names next-token]
  {:reachable true
   :status 200
   :body "raw"
   :json (cond-> {:destinations (mapv (fn [n] {:destination n}) names)
                  :total 3}
           (some? next-token) (assoc :next_token next-token))})

(defn- collect-destinations!
  "Collects with http/fetch answering a destinations URL by its from offset
   (0 without one) out of pages. Returns the destinations evidence and the
   destinations URLs that were fetched."
  [pages opts]
  (let [asked (atom [])]
    (with-redefs [http/fetch (fn [url & _]
                               (if (str/includes? url "/federation/destinations")
                                 (do (swap! asked conj url)
                                     (get pages (parse-long (or (second (re-find #"[?&]from=(\d+)" url)) "0"))))
                                 {:reachable false :error "refused"}))]
      (let [evidence (binding [*err* (java.io.StringWriter.)]
                       (synapse/collect-evidence! (merge {:domain "d" :host "h"} opts)))]
        {:destinations (get evidence "destinations")
         :asked @asked}))))

(deftest collect-evidence-reads-every-page-test
  (let [failing {:destination "dead.org" :failure_ts 1720000000000 :retry_interval 3600000}
        {:keys [destinations]} (collect-destinations!
                                {0 (page ["good.org"] "1000")
                                 1000 (assoc-in (page [] nil) [:json :destinations] [failing])}
                                {:admin-token "t"})]
    (is (= [{:destination "good.org"} failing] (-> destinations :json :destinations)))
    (is (nil? (-> destinations :json :next_token)))))

(deftest no-admin-token-fetches-no-destinations-test
  (let [{:keys [destinations asked]} (collect-destinations! {0 (page ["good.org"] nil)} {})]
    (is (nil? destinations))
    (is (= [] asked))))

(defn- read-pages
  "Reads pages, a function of the offset, with opts. Returns the result and
   the offsets asked for, in order."
  ([pages] (read-pages pages {}))
  ([pages opts]
   (let [asked (atom [])
         result (synapse/read-destinations (fn [from] (swap! asked conj from) (pages from)) opts)]
     {:result result :asked @asked})))

(defn- names
  [result]
  (map :destination (-> result :json :destinations)))

(deftest read-destinations-follows-tokens-to-the-end-test
  (let [{:keys [result asked]} (read-pages {0 (page ["a"] "1000")
                                            1000 (page ["b"] "2000")
                                            2000 (page ["c"] nil)})]
    (is (= [0 1000 2000] asked))
    (is (= {:reachable true
            :status 200
            :pages 3
            :json {:destinations [{:destination "a"} {:destination "b"} {:destination "c"}] :total 3}}
           result))))

(deftest an-integer-token-is-followed-test
  (is (= [0 1000] (:asked (read-pages {0 (page ["a"] 1000) 1000 (page ["b"] nil)})))))

(deftest a-first-page-without-destinations-comes-back-unchanged-test
  (doseq [response [{:reachable true :status 401 :json {:errcode "M_UNKNOWN_TOKEN"}}
                    {:reachable false :error "refused"}
                    {:reachable true :status 200 :body "<!doctype html>" :json nil}]]
    (is (= {:result response :asked [0]} (read-pages {0 response})))))

(deftest a-token-that-does-not-advance-stops-the-read-test
  (doseq [token ["1000" "500" "abc" "-1" -1 "" false]]
    (let [{:keys [result asked]} (read-pages {0 (page ["a"] "1000") 1000 (page ["b"] token)})]
      (is (= [0 1000] asked) (pr-str token))
      (is (= ["a" "b"] (names result)) (pr-str token))
      (is (= token (-> result :json :next_token)) (pr-str token))
      (is (= (str "next_token " (pr-str token) " does not advance past 1000") (:incomplete result))))))

(deftest a-page-that-fails-keeps-the-destinations-read-before-it-test
  (doseq [[response reason] [[{:reachable true :status 502} "the page from 1000 answered HTTP 502"]
                             [{:reachable false :error "timeout"} "the page from 1000 was unreachable: timeout"]
                             [{:reachable true :status 200 :json nil} "the page from 1000 had no destinations list"]]]
    (let [{:keys [result]} (read-pages {0 (page ["a"] "1000") 1000 response})]
      (is (http/ok? result))
      (is (= ["a"] (names result)))
      (is (= "1000" (-> result :json :next_token)))
      (is (= reason (:incomplete result))))))

(deftest a-read-is-bounded-in-pages-and-time-test
  (let [endless (fn [from] (page [(str from)] (str (+ from 1000))))]
    (let [{:keys [result asked]} (read-pages endless {:max-pages 3})]
      (is (= [0 1000 2000] asked))
      (is (= "3000" (-> result :json :next_token)))
      (is (= "stopped after 3 pages" (:incomplete result))))
    (let [clock (atom 0)
          {:keys [result asked]} (read-pages (fn [from] (reset! clock 150) (endless from))
                                             {:budget-ms 100 :now-ms #(deref clock)})]
      (is (= [0] asked))
      (is (= "1000" (-> result :json :next_token)))
      (is (= "stopped after 150 ms" (:incomplete result))))))
