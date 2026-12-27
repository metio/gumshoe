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
