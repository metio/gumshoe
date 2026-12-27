;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns gumshoe.recording-test
  (:require [babashka.fs :as fs]
            [briko.edn :as edn]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [gumshoe.recording :as recording]
            [gumshoe.render :as render]
            [gumshoe.shell :as shell]))

(deftest book-slug-test
  (testing "the slug is the book path without the top directory or extension"
    (is (= "kubernetes/nodes/drain" (recording/book-slug "runbooks/kubernetes/nodes/drain.clj")))
    (is (= "ceph/upgrade" (recording/book-slug "playbooks/ceph/upgrade.clj")))
    (testing "even from an absolute path"
      (is (= "kubernetes/nodes/drain"
             (recording/book-slug "/home/seb/repo/runbooks/kubernetes/nodes/drain.clj"))))))

(deftest redaction-test
  (testing "secret-looking option values never reach the recording"
    (is (recording/secret-key? :token))
    (is (recording/secret-key? :admin-secret))
    (is (recording/secret-key? :prometheus-password))
    (is (not (recording/secret-key? :namespace)))
    (is (= {:namespace "moodle" :token "<redacted>" :admin-secret "<redacted>" :node "worker-1"}
           (recording/redact {:namespace "moodle" :token "s3cr3t" :admin-secret "matrix/admin" :node "worker-1"})))))

(defrecord ^:private Picked [name])

(defn- read-back
  "The value the recording file at path holds, read as a reader of
   recordings reads it."
  [path]
  (edn/read-string (slurp path) {:readers render/edn-readers}))

(deftest every-recording-file-reads-back-whatever-the-run-put-in-it
  (let [dir (str (fs/create-temp-dir))
        bidi (str "a" (char 0x202e) "b")]
    (try
      (with-redefs [recording/base-directory dir]
        (let [path (binding [*print-length* 2 *print-level* 1]
                     (recording/save! {:book-file "runbooks/a/b.clj" :description bidi :outcome :ok
                                       :opts {:node (keyword bidi) :picked (->Picked "x")
                                              :at (java.time.LocalDate/of 2026 11 30) :list (vec (range 5))}}))
              meta-text (slurp (str path "/meta.edn"))
              input (read-back (str path "/input.edn"))]
          (is (string? path) "the recording was written")
          (is (= bidi (:description (read-back (str path "/meta.edn")))) "a hidden code point reads back")
          (is (not (re-find #"\x{202e}" meta-text)) "and is never written raw")
          (is (= (keyword bidi) (:node input)) "a keyword EDN cannot spell reads back through its tag")
          (is (= {:name "x"} (:picked input)) "a record is written as its fields")
          (is (= "2026-11-30" (:at input)) "a value EDN has no literal for is written as its string")
          (is (= [0 1 2 3 4] (:list input)) "the caller's print vars do not cut the file")
          (is (vector? (read-back (str path "/selections.edn"))))))
      (finally (fs/delete-tree dir)))))

(defn- save-at!
  "Saves a run of runbooks/a/b.clj described by description, on a clock that
   stands at stamp."
  [stamp description]
  (with-redefs-fn {#'recording/timestamp (constantly stamp)
                   #'shell/recording (constantly [(str "kubectl delete pvc " description)])}
    #(recording/save! {:book-file "runbooks/a/b.clj" :description description :outcome :ok
                       :opts {:pvc description}})))

(deftest runs-in-one-second-save-to-their-own-directories
  (fs/with-temp-dir [dir {}]
    (with-redefs [recording/base-directory (str dir)]
      (let [stamp "20261223-120000"
            runs ["data-a" "data-b" "data-c"]
            paths (mapv #(save-at! stamp %) runs)]
        (is (= (mapv #(str (fs/path dir "a" "b" (str stamp %))) ["" "-2" "-3"]) paths)
            "the first run takes the stamp, each later one the next suffix")
        (doseq [[run path] (map vector runs paths)]
          (testing run
            (is (= run (:description (read-back (str path "/meta.edn")))))
            (is (= {:pvc run} (read-back (str path "/input.edn"))))
            (is (= [(str "kubectl delete pvc " run)]
                   (filterv #(str/starts-with? % "kubectl")
                            (str/split-lines (slurp (str path "/commands.sh"))))))))))))

(deftest a-run-that-finds-every-directory-name-taken-saves-nothing
  (fs/with-temp-dir [dir {}]
    (with-redefs [recording/base-directory (str dir)]
      (let [stamp "20261223-120000"
            parent (fs/path dir "a" "b")]
        (doseq [n (range 1 101)]
          (fs/create-dirs (fs/path parent (if (= 1 n) stamp (str stamp "-" n)))))
        (is (nil? (save-at! stamp "data-a")) "the book still runs to its end")
        (is (= 100 (count (fs/list-dir parent))) "no further name is tried")
        (is (every? #(empty? (fs/list-dir %)) (fs/list-dir parent))
            "no other run's directory is written to")))))
