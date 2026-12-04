;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns conformance-fixture.threaded
  "A casebook library whose one gumshoe call is threaded through ->, which
   hands it the context as its first argument."
  (:require [gumshoe.kubectl :as kubectl]))

(defn pods
  [context]
  (-> context (kubectl/get-all "pods")))
