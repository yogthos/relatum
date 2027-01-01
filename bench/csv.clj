;; Bench relatum.csv parse and typed read-rows/insert.
;; Run: jolt bench/csv.clj [N]   (default N = 20000)

(require '[relatum.csv :as csv]
         '[relatum.schema :as s]
         '[relatum.core :as rc])

(def N (if-let [a (first *command-line-args*)] (Long/parseLong a) 20000))

(s/create-table* :csv-bench
  [[:id :int :primary :key]
   [:dept :keyword]
   [:name :text]
   [:salary :real]
   [:active :bool]])

(def depts ["eng" "sales" "ops" "hr" "finance"])

(def sample-csv
  (let [sb (StringBuilder.)]
    (.append sb "id,dept,name,salary,active\n")
    (dotimes [i N]
      (.append sb (inc i))
      (.append sb ",")
      (.append sb (nth depts (mod i 5)))
      (.append sb ",")
      (if (zero? (mod i 20))
        (do (.append sb "\"User, ") (.append sb i) (.append sb "\""))
        (do (.append sb "user_") (.append sb i)))
      (.append sb ",")
      (.append sb (+ 50000.25 (* 1.5 (mod i 1000))))
      (.append sb ",")
      (.append sb (if (even? i) "true" "false"))
      (.append sb "\n"))
    (str sb)))

(defn- now [] (System/nanoTime))

(defn- bench [label f]
  (dotimes [_ 2] (f))
  (let [t0 (now)
        _ (f)
        per (- (now) t0)
        iters (max 1 (min 50 (long (/ 3.0e8 (max 1 per)))))
        best (apply min
                    (repeatedly 3
                      #(let [s (now)]
                         (dotimes [_ iters] (f))
                         (- (now) s))))
        ms (/ best iters 1.0e6)]
    (println (format "%-32s %8.3f ms/op" label ms))
    ms))

(println "N =" N "rows," (count sample-csv) "chars")
(println)
(bench "csv/parse" #(csv/parse sample-csv))
(bench "csv/read-rows (typed)" #(csv/read-rows :csv-bench sample-csv))
