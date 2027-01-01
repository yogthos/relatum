(ns ^:no-doc relatum.engine.native
  "Small numeric kernels used by the dataflow engine's hot loops.

  Jolt native regions compile a numeric subset (primitive arrays, scalars,
  arithmetic) to native code. Row maps, sets and map iteration cannot be
  expressed in that subset, so index bucket/row loops that need those stay in
  ordinary clojure; sums over primitive arrays (nested index bucket counts and
  work-report totals) do fit and are done here."
  (:require [jolt.native :refer [native]]))

(defn sum-longs
  "Sum a borrowed long-array in a Jolt native region."
  ^long [^longs xs]
  (native ^:hold-gc [^longs xs]
    (let [n (alength xs)]
      (loop [i 0 s 0]
        (if (< i n)
          (recur (inc i) (+ s (aget xs i)))
          s)))))

(defn sum-sizes
  "Count a collection's values by their integer sizes, returning the sum.
  Sizes are collected into a long-array and summed natively when there is more
  than one; a single value avoids the array round-trip."
  ^long [sizes]
  (let [v (vec sizes)
        n (count v)]
    (cond
      (zero? n) 0
      (= 1 n) (long (first v))
      :else (sum-longs (long-array v)))))
