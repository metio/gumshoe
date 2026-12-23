;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns gumshoe.quantity
  "Parsing Kubernetes resource quantities into comparable numbers. CPU comes
   out in cores ('100m' -> 0.1), memory in bytes ('128Mi' -> 134217728), and
   plain counts stay themselves. Anything unparseable is nil, so a surprising
   value degrades to 'unknown' instead of a crash."
  (:require [clojure.string :as str]))

(def ^:private suffix-factors
  {""   1.0
   "m"  1e-3
   "k"  1e3   "M"  1e6   "G"  1e9   "T"  1e12  "P"  1e15  "E"  1e18
   "Ki" 1024.0
   "Mi" 1048576.0
   "Gi" 1073741824.0
   "Ti" 1.099511627776E12
   "Pi" 1.125899906842624E15
   "Ei" 1.152921504606846976E18})

(def ^:private quantity-pattern
  ;; The grammar apimachinery's resource.ParseQuantity accepts: an optional
  ;; sign, a decimal that may start or end with its point ('.5', '1.'), then
  ;; either a decimal exponent ('129e6', '1E3', '5e-1') or an SI suffix. A bare
  ;; 'E' with no digits after it is the exa suffix; with digits it is an
  ;; exponent.
  #"([+-]?(?:\d+(?:\.\d*)?|\.\d+))(?:([eE][+-]?\d+)|([a-zA-Z]*))")

(defn quantity->number
  "A Kubernetes quantity as a double, or nil when it can not be parsed. A value
   too large for a double (an exponent of thousands) is nil as well, so a
   comparison never runs against infinity."
  [value]
  (when-let [[_ number exponent suffix] (re-matches quantity-pattern (str/trim (str value)))]
    (let [result (if exponent
                   (Double/parseDouble (str number exponent))
                   (when-let [factor (get suffix-factors suffix)]
                     (* (Double/parseDouble number) factor)))]
      (when (and result (Double/isFinite result))
        result))))

(defn at-least?
  "Whether quantity a is at least quantity b, compared as numbers, so '1Ti'
   is at least '1024Gi'. False when either does not parse: a value nobody
   can read never satisfies a bound."
  [a b]
  (let [x (quantity->number a)
        y (quantity->number b)]
    (boolean (and x y (>= (double x) (double y))))))

(defn same?
  "Whether quantities a and b are the same amount, so '1Ti' and '1024Gi'
   are. False when either does not parse."
  [a b]
  (let [x (quantity->number a)
        y (quantity->number b)]
    (boolean (and x y (== (double x) (double y))))))

(defn sum
  "Sums a seq of quantities, skipping any that do not parse."
  [values]
  (reduce + 0.0 (keep quantity->number values)))

(defn ratio
  "used/total as a double, or nil when either side is unparseable or total is
   zero."
  [used total]
  (let [u (quantity->number used)
        t (quantity->number total)]
    (when (and u t (pos? t))
      (/ u t))))

(def ^:private exact-factors
  {""   1M
   "n"  1E-9M "u" 1E-6M "m" 1E-3M
   "k"  1E3M  "M" 1E6M  "G" 1E9M  "T" 1E12M "P" 1E15M "E" 1E18M
   "Ki" 1024M
   "Mi" 1048576M
   "Gi" 1073741824M
   "Ti" 1099511627776M
   "Pi" 1125899906842624M
   "Ei" 1152921504606846976M})

(defn quantity->decimal
  "A Kubernetes quantity, a string or a number, as an exact BigDecimal, or
   nil when it can not be parsed. It knows the n and u suffixes the API
   server writes. A decimal exponent beyond 64 either way is nil, so no
   comparison scales by a huge power of ten."
  [value]
  (when (some? value)
    (when-let [[_ number exponent suffix] (re-matches quantity-pattern (str/trim (str value)))]
      (let [n (bigdec number)]
        (if exponent
          (let [digits (str/replace (subs exponent 1) #"^[+-]" "")
                e (when (<= (count digits) 4) (Long/parseLong (str/replace (subs exponent 1) "+" "")))]
            (when (and e (<= -64 e 64)) (.scaleByPowerOfTen ^BigDecimal n (int e))))
          (when-let [factor (get exact-factors suffix)]
            (.multiply ^BigDecimal n ^BigDecimal factor)))))))

(defn same-amount?
  "Whether quantities a and b are exactly the same amount, so '1Gi' and
   '1024Mi' are and '8Ei' and 9223372036854775807 are not. False when
   either does not parse."
  [a b]
  (let [x (quantity->decimal a)
        y (quantity->decimal b)]
    (boolean (and x y (zero? (.compareTo ^BigDecimal x ^BigDecimal y))))))
