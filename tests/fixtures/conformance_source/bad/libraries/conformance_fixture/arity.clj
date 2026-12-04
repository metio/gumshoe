;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns conformance-fixture.arity
  "A casebook library calling a gumshoe function with an argument count it
   does not take: kubectl/get-all takes a context and a type."
  (:require [gumshoe.kubectl :as kubectl]))

(defn pods
  [context]
  (kubectl/get-all context))
