;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns gumshoe.recording-test
  (:require [babashka.fs :as fs]
            [briko.edn :as edn]
            [clojure.test :refer [deftest is testing]]
            [gumshoe.recording :as recording]
            [gumshoe.render :as render]))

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
