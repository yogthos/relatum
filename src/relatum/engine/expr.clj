(ns relatum.engine.expr
  (:require [relatum.engine.util :as u]
            [relatum.engine.relvar :as r]
            [relatum.expr :as sem]
            [clojure.core :as clj])
  (:refer-clojure :exclude [< <= > >=]))

(def ^:dynamic *env-deps* nil)

(defn- track-env-dep [k]
  (if *env-deps*
    (set! *env-deps* (conj *env-deps* k))
    (u/raise "Can only use ::rel/env in :extend/:select/:expand statements.")))

(declare row-fn*)

(defn call-expr? [expr]
  (vector? expr))

(defn operator [expr]
  (when (call-expr? expr) (nth expr 0)))

(defn const-expr?
  [expr]
  (cond
    (vector? expr) (contains? #{:_ :relatum.engine/esc} (operator expr))
    (keyword? expr) false
    (fn? expr) false
    :else true))

(defn unwrap-const
  [expr]
  (if (const-expr? expr)
    (if (vector? expr)
      (recur (nth expr 1 nil))
      expr)
    expr))

(defn- plain-col-key? [x]
  (and (keyword? x) (not= :% x)))

(defn- expr-mut-reduction* [expr wrap-ex?]
  (let [xfn (row-fn* expr wrap-ex?)]
    (fn [arg-buf row]
      (if-some [xval (xfn row)]
        (u/add-to-mutable-list arg-buf xval)
        (reduced nil)))))

(defn- unsafe-row-fn-call* [f args wrap-ex?]
  (case (count args)
    0 f
    1 (let [a0 (first args)]
        (cond
          (const-expr? a0)
          (let [c0 (unwrap-const a0)] (fn [_] (f c0)))

          (plain-col-key? a0)
          (fn [row] (f (get row a0)))

          :else
          (let [af (row-fn* a0 wrap-ex?)]
            (fn [row] (f (af row))))))
    2 (let [a0 (nth args 0)
            a1 (nth args 1)
            c0? (const-expr? a0)
            c1? (const-expr? a1)]
        (cond
          (and (not c0?) c1?)
          (let [c1 (unwrap-const a1)]
            (if (plain-col-key? a0)
              (if (identical? = f)
                (fn [row] (= (get row a0) c1))
                (fn [row] (f (get row a0) c1)))
              (let [af (row-fn* a0 wrap-ex?)]
                (fn [row] (f (af row) c1)))))

          (and c0? (not c1?))
          (let [c0 (unwrap-const a0)]
            (if (plain-col-key? a1)
              (if (identical? = f)
                (fn [row] (= c0 (get row a1)))
                (fn [row] (f c0 (get row a1))))
              (let [bf (row-fn* a1 wrap-ex?)]
                (fn [row] (f c0 (bf row))))))

          (and (plain-col-key? a0) (plain-col-key? a1))
          (if (identical? = f)
            (fn [row] (= (get row a0) (get row a1)))
            (fn [row] (f (get row a0) (get row a1))))

          :else
          (let [af (row-fn* a0 wrap-ex?)
                bf (row-fn* a1 wrap-ex?)]
            (fn [row] (f (af row) (bf row))))))
    3 (let [af (row-fn* (nth args 0) wrap-ex?)
            bf (row-fn* (nth args 1) wrap-ex?)
            cf (row-fn* (nth args 2) wrap-ex?)]
        (fn [row] (f (af row) (bf row) (cf row))))
    4 (let [af (row-fn* (nth args 0) wrap-ex?)
            bf (row-fn* (nth args 1) wrap-ex?)
            cf (row-fn* (nth args 2) wrap-ex?)
            df (row-fn* (nth args 3) wrap-ex?)]
        (fn [row] (f (af row) (bf row) (cf row) (df row))))
    5 (let [af (row-fn* (nth args 0) wrap-ex?)
            bf (row-fn* (nth args 1) wrap-ex?)
            cf (row-fn* (nth args 2) wrap-ex?)
            df (row-fn* (nth args 3) wrap-ex?)
            ef (row-fn* (nth args 4) wrap-ex?)]
        (fn [row] (f (af row) (bf row) (cf row) (df row) (ef row))))
    (let [get-args (apply juxt (mapv #(row-fn* % wrap-ex?) args))]
      #(apply f (get-args %)))))

(defn- nil-safe-row-fn-call* [f args wrap-ex?]
  (let [args-fns (mapv #(row-fn* % wrap-ex?) args)]
    (case (count args-fns)
      0 f
      1 (let [[a] args-fns]
          (fn apply1 [row]
            (when-some [aval (a row)]
              (f aval))))
      2 (let [[a b] args-fns]
          (fn apply2 [row]
            (when-some [aval (a row)]
              (when-some [bval (b row)]
                (f aval bval)))))
      (let [as-rf (mapv #(expr-mut-reduction* % wrap-ex?) args)]
        (fn [row]
          (let [arg-buf (u/mutable-list)
                arg-buf (reduce (fn [arg-buf f] (f arg-buf row)) arg-buf as-rf)]
            (when arg-buf
              (apply f (u/iterable-mut-list arg-buf)))))))))

(defn- demunge-expr [expr] (u/best-effort-fn-name expr))

;; not going to use keywords as I do not want
;; exfiltration to be possible using edn user input

(defonce sub-select-first (fn [& _] (u/raise "Cannot use rel/sel1 outside of relic expressions.")))
(defonce sub-select (fn [& _] (u/raise "Cannot use rel/sel outside of relic expressions.")))
(defonce env (fn [& _] (u/raise "Cannot use rel/env outside of relic expressions.")))

;; The ordered comparisons are the pure semantics in relatum.expr, which writ
;; law-checks. These wrappers add the arities the expression language allows: a
;; single argument is vacuously ordered, and more than two chain, so an
;; expression may compare a whole row of values without knowing how many.
(defn- chain
  [step a b more]
  (if (step a b)
    (if (seq more)
      (recur step b (first more) (next more))
      true)
    false))

(defn <
  ([x] true)
  ([x y] (sem/lt x y))
  ([x y & more] (chain sem/lt x y more)))

(defn <=
  ([x] true)
  ([x y] (sem/lte x y))
  ([x y & more] (chain sem/lte x y more)))

(defn >
  ([x] true)
  ([x y] (sem/gt x y))
  ([x y & more] (chain sem/gt x y more)))

(defn >=
  ([x] true)
  ([x y] (sem/gte x y))
  ([x y & more] (chain sem/gte x y more)))

(defn safe-expr-str [expr]
  (cond
    (fn? expr) (demunge-expr expr)

    (keyword? expr) expr

    (vector? expr) (with-out-str (print (mapv safe-expr-str expr)))

    (identical? sub-select-first expr) "sel"

    (identical? sub-select expr) "sel1"

    (identical? env expr) "env"

    :else (str "(" (type expr) ")")))

(defn- add-expr-ex-handler
  "Adds default exception handling to relic function calls, `f` is a function of a row."
  [f expr]
  (fn with-ex-handler [row]
    (try
      (f row)
      (catch NullPointerException e
        (u/raise (str "Null pointer exception thrown by relic expression, consider using " (safe-expr-str (into [:?] expr)))
                 {:expr expr} e))
      (catch Throwable e
        (u/raise (str "Exception thrown by relic expression " (safe-expr-str expr)) {:expr expr} e)))))

(defn- to-function [f]
  (cond
    (identical? clj/< f) <
    (identical? clj/<= f) <=
    (identical? clj/> f) >
    (identical? clj/>= f) >=
    (fn? f) f
    (keyword? f) f
    :else (u/raise "Expected a function in expression prefix position")))

(def ^:dynamic *implicit-joins* nil)

(defn- add-implicit-join [relvar clause]
  (when-some [j *implicit-joins*]
    (set! *implicit-joins* (conj j [relvar clause]))))

(defn- row-fn* [expr wrap-ex?]
  (cond
    (= [] expr) (constantly [])

    (= :% expr) identity

    (vector? expr)
    (let [[f & args] expr]
      (cond
        ;; unsafe ops are matched against sentinel vals
        ;; this avoids exfiltration via injection attack using
        ;; edn data
        (identical? env f)
        (let [[k not-found] args]
          (track-env-dep k)
          (fn [row]
            (-> row ::env (get k not-found))))

        (identical? sub-select f)
        (let [[relvar clause] args
              relvar (r/to-relvar relvar)
              k [relvar clause]]
          (add-implicit-join relvar clause)
          (fn [row]
            (row k)))

        (identical? sub-select-first f)
        (let [[relvar clause] args
              relvar (r/to-relvar relvar)
              k [relvar clause]]
          (add-implicit-join relvar clause)
          (fn [row] (first (row k))))

        :else
        (case f
          :and (let [fns (mapv #(row-fn* % wrap-ex?) args)]
                 (case (count fns)
                   0 (constantly true)
                   1 (let [a (nth fns 0)] (fn [row] (boolean (a row))))
                   2 (let [a (nth fns 0) b (nth fns 1)]
                       (fn [row] (boolean (and (a row) (b row)))))
                   3 (let [a (nth fns 0) b (nth fns 1) c (nth fns 2)]
                       (fn [row] (boolean (and (a row) (b row) (c row)))))
                   (apply every-pred fns)))
          :or (let [fns (mapv #(row-fn* % wrap-ex?) args)]
                (case (count fns)
                  0 (constantly nil)
                  1 (let [a (nth fns 0)] (fn [row] (let [v (a row)] (when v v))))
                  2 (let [a (nth fns 0) b (nth fns 1)]
                      (fn [row] (or (a row) (let [v (b row)] (when v v)))))
                  3 (let [a (nth fns 0) b (nth fns 1) c (nth fns 2)]
                      (fn [row] (or (a row) (b row) (let [v (c row)] (when v v)))))
                  (apply some-fn fns)))
          :not (unsafe-row-fn-call* not args wrap-ex?)
          :if (let [[c t e] (map #(row-fn* % wrap-ex?) args)]
                (if e
                  (fn [row]
                    (if (c row)
                      (t row)
                      (e row)))
                  (fn [row]
                    (when (c row)
                      (t row)))))

          :relatum.engine/get
          (let [[k not-found] args]
            (fn [row] (row k not-found)))

          (:relatum.engine/esc :_)
          (let [[v] args]
            (constantly v))

          (:relatum.engine/nil-safe :?)
          (let [[f & args] args
                raw (nil-safe-row-fn-call* (to-function f) args wrap-ex?)]
            (if wrap-ex? (add-expr-ex-handler raw expr) raw))

          (:relatum.engine/unsafe :!)
          (let [[f & args] args]
            (unsafe-row-fn-call* (to-function f) args wrap-ex?))

          (let [raw (unsafe-row-fn-call* (to-function f) args wrap-ex?)]
            (if wrap-ex? (add-expr-ex-handler raw expr) raw)))))

    (keyword? expr) expr

    (fn? expr) expr

    :else (constantly expr)))

(defn row-fn
  "Compile a relic expression to a function of a row with per-expression error wrapping."
  [expr]
  (row-fn* expr true))

(defn row-fn-raw
  "Compile a relic expression without per-row try/catch wrappers. Callers running
  over batches should enclose the batch loop in one outer try/catch and re-run
  failing rows via `row-fn` to preserve identical exception messages and ex-data."
  [expr]
  (row-fn* expr false))

(defn eq-expr? [expr]
  (= = (operator expr)))

(defn- binary-dyn-const?
  ([expr]
   (when (and (call-expr? expr) (= 3 (count expr)))
     (let [[_ a b] expr]
       (binary-dyn-const? a b))))
  ([a b]
   (and (or (const-expr? a)
            (const-expr? b))
        (or (not (const-expr? a))
            (not (const-expr? b))))))

(defn eq-to-const?
  "True if [= a b] where either a or b is const (but not both)"
  [expr]
  (and (eq-expr? expr)
       (binary-dyn-const? expr)))

(defn destructure-const-test
  "If expr is a simple test, [op const-expr expr] or [op expr const-expr].

  Where op is =,<,>,>=,<=.

  Return a map :test (:=, :< :<= :>= :>), :const (expr), :row (expr).

  Test should always be applied in the following order (test row const), (test is flipped if operands in different order)

  Used for choosing :where plans according to indexes."
  [expr]
  (when (binary-dyn-const? expr)
    (let [[op a b] expr
          c (if (const-expr? a) (unwrap-const a) (unwrap-const b))
          d (if (const-expr? a) b a)
          t (fn [t]
              {:test t
               :const c
               :row d})
          ab (not (identical? d b))]
      (condp identical? op
        clj/< (t (if ab :< :>))
        < (t (if ab :< :>))

        clj/<= (t (if ab :<= :>=))
        <= (t (if ab :<= :>=))

        clj/> (t (if ab :> :<))
        > (t (if ab :> :<))

        clj/>= (t (if ab :>= :<=))
        >= (t (if ab :>= :<=))

        = (t :=)

        nil))))