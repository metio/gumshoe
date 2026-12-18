;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns gumshoe.claim-volume-line-test
  "Every book that deletes a PersistentVolumeClaim says in its confirmation
   what happens to the bound volume: under the Delete reclaim policy the
   volume and the data on it are destroyed with the claim."
  (:require [briko.json :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [gumshoe.cleanup :as cleanup]
            [gumshoe.deletion :as deletion]
            [gumshoe.mutation :as mutation]
            [gumshoe.shell :as shell]
            [gumshoe.testing.commands :as commands]))

(def ^:private claim
  {:metadata {:namespace "shop" :name "data-web-0"} :spec {:volumeName "pv-1"}})

(defn- volume
  "A PersistentVolume pv-1 with the given reclaim policy."
  [policy]
  {:metadata {:name "pv-1"} :spec {:persistentVolumeReclaimPolicy policy}})

(deftest the-line-names-the-reclaim-policy
  (is (= "its volume pv-1 has reclaim policy Delete - the volume and the data on it are destroyed with the claim"
         (cleanup/claim-volume-line claim {:volume (volume "Delete")})))
  (is (= "its volume pv-1 has reclaim policy Retain - the volume and its data stay, as a Released PersistentVolume"
         (cleanup/claim-volume-line claim {:volume (volume "Retain")})))
  (is (str/includes? (cleanup/claim-volume-line claim {:volume (volume "Recycle")}) "scrubbed"))
  (is (= "the reclaim policy of its volume pv-1 could not be read - under Delete the volume and the data on it are destroyed with the claim"
         (cleanup/claim-volume-line claim {:unread true})))
  (is (= "its volume pv-1 no longer exists" (cleanup/claim-volume-line claim {:volume nil})))
  (is (= "the claim is bound to no volume, so no data is deleted with it"
         (cleanup/claim-volume-line (assoc claim :spec {}) nil))))

(defn- kubectl
  "A kubectl answering the claim, its volume and every namespace listing;
   volume-answer answers the read of the volume."
  [volume-answer]
  (fn [& argv]
    (cond
      (some #{"persistentvolumes"} argv) volume-answer
      (and (some #{"persistentvolumeclaims"} argv) (some #{"data-web-0"} argv))
      {:exit 0 :out (json/write-string claim) :err ""}
      :else {:exit 0 :out (json/write-string {:items []}) :err ""})))

(deftest objects-delete-says-the-volume-is-destroyed
  (shell/with-runner (commands/answering (kubectl {:exit 0 :out (json/write-string (volume "Delete")) :err ""}))
    (is (= ["its volume pv-1 has reclaim policy Delete - the volume and the data on it are destroyed with the claim"]
           (deletion/read-dependents "ctx" {:type "persistentvolumeclaims" :namespace "shop" :name "data-web-0"})))))

(deftest objects-delete-says-when-the-policy-is-unknown
  (shell/with-runner (commands/answering (kubectl {:exit 1 :out "" :err "Error from server (Forbidden): persistentvolumes is forbidden"}))
    (is (= ["the reclaim policy of its volume pv-1 could not be read - under Delete the volume and the data on it are destroyed with the claim"]
           (deletion/read-dependents "ctx" {:type "persistentvolumeclaims" :namespace "shop" :name "data-web-0"})))))

(deftest objects-delete-adds-nothing-for-other-types
  (shell/with-runner (commands/answering (kubectl {:exit 0 :out "{}" :err ""}))
    (is (= [] (deletion/read-dependents "ctx" {:type "configmaps" :namespace "shop" :name "c"})))))

(deftest delete-unused-confirms-with-the-same-line
  (let [spec (with-redefs [mutation/book identity] (load-file "runbooks/kubernetes/volumes/delete_unused.clj"))
        derived (shell/with-runner (commands/answering (kubectl {:exit 0 :out (json/write-string (volume "Retain")) :err ""}))
                  ((:derive spec) {:context "ctx" :object claim}))]
    (is (= ["delete shop/data-web-0"
            "its volume pv-1 has reclaim policy Retain - the volume and its data stay, as a Released PersistentVolume"]
           ((:items spec) (merge {:target "shop/data-web-0"} derived))))
    (testing "the same function words both books"
      (is (= (:volume-line derived)
             (cleanup/claim-volume-line claim {:volume (volume "Retain")}))))))

(deftest objects-delete-says-what-a-statefulset-does-to-the-volumes-of-its-claims
  (let [statefulset {:metadata {:namespace "shop" :name "web"}
                     :spec {:replicas 1
                            :selector {:matchLabels {:app "web"}}
                            :volumeClaimTemplates [{:metadata {:name "data"}}]
                            :persistentVolumeClaimRetentionPolicy {:whenDeleted "Delete"}}}
        labelled (assoc-in claim [:metadata :labels] {:app "web"})
        runner (fn [& argv]
                 (cond
                   (some #{"persistentvolumes"} argv) {:exit 0 :out (json/write-string (volume "Delete")) :err ""}
                   (some #{"statefulsets"} argv) {:exit 0 :out (json/write-string {:items [statefulset]}) :err ""}
                   (some #{"persistentvolumeclaims"} argv) {:exit 0 :out (json/write-string {:items [labelled]}) :err ""}
                   :else {:exit 0 :out (json/write-string {:items []}) :err ""}))]
    (shell/with-runner (commands/answering runner)
      (is (= ["its 1 PersistentVolumeClaim(s) are deleted with it, since persistentVolumeClaimRetentionPolicy.whenDeleted is Delete: data-web-0"
              "claim data-web-0: its volume pv-1 has reclaim policy Delete - the volume and the data on it are destroyed with the claim"]
             (deletion/read-dependents "ctx" {:type "statefulsets" :namespace "shop" :name "web"}))))))
