(ns traveling-salesman
  "Traveling Salesman Problem (TSP) example using Mister Rogers.
   Showcases:
   - Built-in n/two-opt-circular neighborhood
   - O(1) incremental :score-delta (returning nil for other move types in :vnd)
   - Swapping strategies (:random-descent, :simulated-annealing, :parallel-tempering,
     :piped, :vnd) and benchmarking with mr/compare-strategies."
  (:require [clojure.tools.reader.edn :as edn]
            [mister-rogers.core :as mr]
            [mister-rogers.neighborhood :as n]
            [mister-rogers.random :as rng]))

(defmacro ^:private aget2 [a i j]
  `(aget ^"[D" (aget ~(with-meta a {:tag "[[D"}) ~i) ~j))

(defmacro ^:private aset2 [a i j v]
  `(aset ^"[D" (aget ~(with-meta a {:tag "[[D"}) ~i) ~j (double ~v)))

(defn read-tsp-file
  "Reads a lower-triangular TSP distance file into {:n int :distances double[][]}."
  [filename]
  (let [nums (edn/read-string (str \[ (slurp filename) \]))
        n (long (first nums))
        m (make-array Double/TYPE n n)
        vals-seq (rest nums)]
    (loop [i 1 j 0 vs vals-seq]
      (when (and (< i n) (seq vs))
        (let [d (double (first vs))]
          (aset2 m i j d)
          (aset2 m j i d)
          (if (< (inc j) i)
            (recur i (inc j) (rest vs))
            (recur (inc i) 0 (rest vs))))))
    {:n n :distances m}))

(defn tsp-init [{:keys [n]}]
  (fn [] (rng/shuffle (range n))))

(defn tsp-score [{:keys [n distances]}]
  (let [^"[[D" dist distances
        n (long n)
        decn (dec n)]
    (fn [tour]
      (+ (aget2 dist (long (nth tour 0)) (long (nth tour decn)))
         (loop [i 0 total 0.0]
           (if (== i decn)
             total
             (recur (inc i)
                    (+ total (aget2 dist (long (nth tour i)) (long (nth tour (inc i))))))))))))

(defn tsp-score-delta
  "O(1) delta evaluator for :two-opt-circular moves.
   Returns nil for other move types (e.g., n/swap or n/insert in :vnd),
   allowing Mister Rogers to fall back automatically to full :score."
  [{:keys [n distances]}]
  (let [^"[[D" dist distances
        n (long n)]
    (fn [move tour ^double cur-len]
      (when (= :two-opt-circular (n/move-type move))
        (let [i (long (:i move))
              j (long (:j move))]
          (if (or (== (rem (inc j) n) i) (== (rem (+ 2 j) n) i))
            cur-len
            (let [before (long (nth tour (rem (+ n (dec i)) n)))
                  first- (long (nth tour i))
                  last-  (long (nth tour j))
                  after  (long (nth tour (rem (inc j) n)))]
              (+ (- cur-len
                    (aget2 dist before first-)
                    (aget2 dist last- after))
                 (aget2 dist before last-)
                 (aget2 dist first- after)))))))))

(defn make-tsp-problem [data]
  {:goal        :minimize
   :init        (tsp-init data)
   :score       (tsp-score data)
   :score-delta (tsp-score-delta data)})

(defn demo
  "Runs a side-by-side comparison on examples/data/TSP2.txt (48 cities)."
  ([] (demo "examples/data/TSP2.txt" 2))
  ([filename seconds]
   (let [data (read-tsp-file filename)
         prob (make-tsp-problem data)]
     (mr/compare-strategies
      prob
      {:neighborhood n/two-opt-circular
       :strategies   {:rd    {:strategy :random-descent}
                      :sa    {:strategy :simulated-annealing}
                      :pt    {:strategy :parallel-tempering :replicas 8}
                      :piped {:strategy :piped
                              :stages   [{:strategy :parallel-tempering
                                          :replicas 8
                                          :stop     {:max-runtime (* 0.8 seconds)}}
                                         {:strategy :steepest-descent}]}}
       :stop         {:max-runtime seconds}
       :runs         2}))))
