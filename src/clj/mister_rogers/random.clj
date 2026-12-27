(ns mister-rogers.random
  "ThreadLocalRandom-backed random utilities safe for multi-threaded
   search strategies such as Parallel Tempering."
  (:refer-clojure :exclude [rand-nth shuffle])
  (:import [java.util.concurrent ThreadLocalRandom]))

(defn uniform
  "Returns a uniformly distributed random long:
   - 0-arity: any long
   - 1-arity [hi]: in [0, hi)
   - 2-arity [lo hi]: in [lo, hi)"
  (^long []
   (.nextLong (ThreadLocalRandom/current)))
  (^long [^long hi]
   (when (<= hi 0)
     (throw (ex-info "Upper bound for uniform must be > 0" {:hi hi})))
   (.nextLong (ThreadLocalRandom/current) hi))
  (^long [^long lo ^long hi]
   (when (<= hi lo)
     (throw (ex-info "Upper bound must be > lower bound for uniform" {:lo lo :hi hi})))
   (.nextLong (ThreadLocalRandom/current) lo hi)))

(defn rand-double
  "Returns a uniformly distributed random double:
   - 0-arity: in [0.0, 1.0)
   - 1-arity [hi]: in [0.0, hi)
   - 2-arity [lo hi]: in [lo, hi)"
  (^double []
   (.nextDouble (ThreadLocalRandom/current)))
  (^double [^double hi]
   (.nextDouble (ThreadLocalRandom/current) 0.0 hi))
  (^double [^double lo ^double hi]
   (.nextDouble (ThreadLocalRandom/current) lo hi)))

(defn rand-bool
  "Returns a random boolean (50/50 by default, or true with probability p)."
  ([]
   (.nextBoolean (ThreadLocalRandom/current)))
  ([^double p]
   (< (.nextDouble (ThreadLocalRandom/current)) p)))

(defn rand-nth
  "Returns a random element of a sequential/counted collection using ThreadLocalRandom."
  [coll]
  (let [n (count coll)]
    (when (zero? n)
      (throw (ex-info "Cannot pick rand-nth from empty collection" {:coll coll})))
    (nth coll (.nextInt (ThreadLocalRandom/current) n))))

(defn shuffle
  "Returns a new vector with the elements of coll randomly shuffled using ThreadLocalRandom."
  [coll]
  (let [arr (object-array coll)
        n (alength arr)
        rnd (ThreadLocalRandom/current)]
    (loop [i (dec n)]
      (when (> i 0)
        (let [j (.nextInt rnd (inc i))
              tmp (aget arr i)]
          (aset arr i (aget arr j))
          (aset arr j tmp)
          (recur (dec i)))))
    (vec arr)))

(defn sample
  "Returns a vector of k distinct elements sampled uniformly without replacement from coll."
  [^long k coll]
  (let [arr (object-array coll)
        n (alength arr)
        rnd (ThreadLocalRandom/current)]
    (when (or (< k 0) (> k n))
      (throw (ex-info "Sample size k must be in [0, (count coll)]" {:k k :n n})))
    (loop [i 0]
      (when (< i k)
        (let [j (+ i (.nextInt rnd (- n i)))
              tmp (aget arr i)]
          (aset arr i (aget arr j))
          (aset arr j tmp)
          (recur (inc i)))))
    (let [out (transient [])]
      (loop [i 0]
        (if (< i k)
          (do (conj! out (aget arr i))
              (recur (inc i)))
          (persistent! out))))))

(defn weighted
  "Given a map of {choice weight}, selects a choice with probability proportional
   to its positive numeric weight."
  [weight-map]
  (when (empty? weight-map)
    (throw (ex-info "weight-map must not be empty" {})))
  (let [total (double (reduce (fn [^double acc [_ w]]
                                (let [dw (double w)]
                                  (when (< dw 0.0)
                                    (throw (ex-info "Weights must be non-negative" {:weight w})))
                                  (+ acc dw)))
                              0.0
                              weight-map))]
    (when (<= total 0.0)
      (throw (ex-info "Total weight must be > 0" {:weight-map weight-map})))
    (let [r (* (.nextDouble (ThreadLocalRandom/current)) total)]
      (loop [entries (seq weight-map)
             acc 0.0]
        (let [[k w] (first entries)
              acc' (+ acc (double w))]
          (if (or (< r acc') (nil? (next entries)))
            k
            (recur (next entries) acc')))))))

(defn geometric
  "Returns a sample from the geometric distribution with success probability p in (0, 1]."
  ^long [^double p]
  (when (or (<= p 0.0) (> p 1.0))
    (throw (ex-info "Probability p for geometric must be in (0, 1]" {:p p})))
  (if (== p 1.0)
    1
    (long (Math/ceil (/ (Math/log (- 1.0 (.nextDouble (ThreadLocalRandom/current))))
                        (Math/log (- 1.0 p)))))))
