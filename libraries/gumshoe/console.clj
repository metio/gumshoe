;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns gumshoe.console
  "Where a book asks the operator: the briko.prompt Console questions are
   asked through, and the options every question and picker passes on, so
   attendance is decided the same way everywhere (gumshoe.stdout/attended?)."
  (:require [briko.prompt :as prompt]
            [gumshoe.stdout :as stdout]))

(def ^:dynamic *console*
  "The briko.prompt Console questions are asked through: the controlling
   terminal, unless with-console binds another, as tests bind a
   briko.prompt.fake console."
  prompt/tty)

(defmacro with-console
  "Evaluates body with questions asked through console, a briko.prompt
   Console."
  [console & body]
  `(binding [*console* ~console] ~@body))

(defn options
  "The briko.prompt options of a question: the bound console, the run's
   terminal, and the runtime's console deciding attendance where the
   streams cannot be told (see gumshoe.stdout/attended?)."
  []
  {:console *console* :terminal (stdout/terminal) :when-unknown :console})
