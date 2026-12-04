;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns gumshoe.der
  "Reads the few DER structures gumshoe needs from X.509 data: a tag, a
   length and the content bytes of each element, the elements of a
   SEQUENCE, an OBJECT IDENTIFIER as its dotted string, and an INTEGER.

   Only the definite-length form DER allows is read. Every function is pure
   and throws an ex-info on bytes that are not well-formed DER, so a caller
   reading foreign data catches once around the whole parse."
  (:import (java.math BigInteger)
           (java.util Arrays)))

(def tags
  {:integer 0x02
   :bit-string 0x03
   :octet-string 0x04
   :null 0x05
   :oid 0x06
   :sequence 0x30})

(defn- byte-at
  [^bytes bs i]
  (when-not (< -1 i (alength bs))
    (throw (ex-info "DER data ends inside an element" {:offset i :length (alength bs)})))
  (bit-and 0xff (aget bs i)))

(defn element
  "The element starting at offset of bs, as {:tag :start :end}: :start is
   the first content byte and :end the byte after the last."
  [^bytes bs offset]
  (let [tag (byte-at bs offset)
        first-length (byte-at bs (inc offset))
        [length header]
        (if (< first-length 0x80)
          [first-length 2]
          (let [n (bit-and first-length 0x7f)]
            (when (or (zero? n) (> n 4))
              (throw (ex-info "DER length form not supported" {:offset offset :length-bytes n})))
            [(reduce (fn [acc i] (+ (* acc 256) (byte-at bs (+ offset 2 i)))) 0 (range n))
             (+ 2 n)]))
        start (+ offset header)
        end (+ start length)]
    (when (> end (alength bs))
      (throw (ex-info "DER element runs past the data" {:offset offset :end end :length (alength bs)})))
    {:tag tag :start start :end end}))

(defn content
  "The content bytes of an element of bs."
  ^bytes [^bytes bs {:keys [start end]}]
  (Arrays/copyOfRange bs (int start) (int end)))

(defn children
  "The elements inside a constructed element (a SEQUENCE), in order."
  [^bytes bs {:keys [start end]}]
  (loop [offset start
         acc []]
    (if (< offset end)
      (let [e (element bs offset)]
        (recur (:end e) (conj acc e)))
      acc)))

(defn expect
  "e, when its tag is the named one of tags; throws otherwise."
  [e tag]
  (when-not (= (get tags tag) (:tag e))
    (throw (ex-info (format "expected a DER %s, found tag 0x%02x" (name tag) (:tag e)) {:element e :expected tag})))
  e)

(defn oid
  "The dotted string of an OBJECT IDENTIFIER element of bs."
  [^bytes bs e]
  (expect e :oid)
  (let [arcs (loop [i (:start e) value 0 acc []]
               (if (< i (:end e))
                 (let [b (byte-at bs i)
                       value (+ (* value 128) (bit-and b 0x7f))]
                   (if (zero? (bit-and b 0x80))
                     (recur (inc i) 0 (conj acc value))
                     (recur (inc i) value acc)))
                 acc))
        [head & more] arcs]
    (when (nil? head)
      (throw (ex-info "empty DER object identifier" {:element e})))
    (let [[a b] (cond (< head 40) [0 head]
                      (< head 80) [1 (- head 40)]
                      :else [2 (- head 80)])]
      (apply str (interpose "." (concat [a b] more))))))

(defn integer
  "The value of an INTEGER element of bs, as a BigInteger."
  ^BigInteger [^bytes bs e]
  (expect e :integer)
  (BigInteger. (content bs e)))

(defn bit-string
  "The bits of a BIT STRING element of bs as bytes, without the leading
   count of unused bits."
  ^bytes [^bytes bs e]
  (expect e :bit-string)
  (Arrays/copyOfRange bs (int (inc (:start e))) (int (:end e))))
