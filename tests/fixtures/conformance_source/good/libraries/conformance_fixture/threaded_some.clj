;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns conformance-fixture.threaded-some
  "A casebook library whose one gumshoe call is threaded through some->,
   which expands into clojure.core/-> forms."
  (:require [gumshoe.kubectl :as kubectl]))

(defn node-items
  [context]
  (some-> context (kubectl/get-all "nodes") :items))
