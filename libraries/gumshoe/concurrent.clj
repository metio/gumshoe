;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns gumshoe.concurrent
  "Independent reads issued at once, so a phase that needs several of them
   waits for the slowest instead of their sum. briko.concurrent does the
   work; this namespace adds the one rule gumshoe holds every cancelled
   caller to.

   briko.concurrent runs at most :parallelism items at once (two more than
   the processors available unless the caller names a bound) on worker
   threads that carry the caller's dynamic bindings: kubectl/*strict-reads*,
   kubectl/*read-cache* and mutation/*phase* hold in a thunk as they hold
   around the call. It rethrows the first failure in input order as the
   thunk threw it, once the items in flight have finished, and starts no
   item after a failure. A caller interrupted while it waits interrupts the
   workers and starts no further item.

   The rule added here: that InterruptedException leaves the caller's
   interrupt flag set again. briko.concurrent clears it, as a blocking call
   does, but a gumshoe caller that catches the exception and carries on
   must still have every further command refused (gumshoe.shell refuses to
   start one on an interrupted thread), so abandoned work stops."
  (:require [briko.concurrent :as concurrent]))

(def default-parallelism
  "The bound a call uses without :parallelism: two more than the processors
   available (briko.concurrent/default-parallelism)."
  concurrent/default-parallelism)

(defn- keeping-interrupt
  "The value of (f), rethrowing an InterruptedException with the current
   thread's interrupt flag set again."
  [f]
  (try
    (f)
    (catch InterruptedException e
      (.interrupt (Thread/currentThread))
      (throw e))))

(defn all
  "The values of thunks, in the order given, as a vector, run as
   briko.concurrent/all runs them (opts takes :parallelism). An interrupt
   leaves the caller's interrupt flag set."
  ([thunks] (all thunks nil))
  ([thunks opts]
   (keeping-interrupt #(concurrent/all thunks opts))))

(defn map-all
  "(f x) for every x of coll, as a vector in coll's order, run as
   briko.concurrent/map-all runs them (opts takes :parallelism). An
   interrupt leaves the caller's interrupt flag set."
  ([f coll] (map-all f coll nil))
  ([f coll opts]
   (keeping-interrupt #(concurrent/map-all f coll opts))))

(defn values
  "The map of thunks (key -> thunk) with each thunk replaced by its value,
   run as briko.concurrent/values runs them. A :derive that makes several
   independent reads returns it directly:

     (fn [{:keys [context]}]
       (concurrent/values {:present #(present-among context)
                           :pins    #(pin-problems context)}))

   An interrupt leaves the caller's interrupt flag set."
  ([thunks] (values thunks nil))
  ([thunks opts]
   (keeping-interrupt #(concurrent/values thunks opts))))
