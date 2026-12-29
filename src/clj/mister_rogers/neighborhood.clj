(ns mister-rogers.neighborhood
  "Built-in neighborhoods, typed move records, and neighborhood combinators."
  (:require [mister-rogers.protocols :as p]
            [mister-rogers.random :as rng])
  (:import [clojure.lang IEditableCollection IObj Util]
           [java.util.concurrent ThreadLocalRandom]))

;; ---------------------------------------------------------------------------
;; Public helpers
;; ---------------------------------------------------------------------------

(defn apply-move
  "Applies a move (built-in record, BoundMove, ReplaceMove, or custom IMove)
   to `solution`, returning the resulting neighbor solution."
  [move solution]
  (p/apply-move move solution))

(defn move-type
  "Returns the move-type keyword for a move (e.g. :swap, :two-opt, :two-opt-circular,
   :insert, :subset-swap, :subset-add, :subset-remove, :assign, :pair-swap, :replace,
   or a custom neighborhood's :move-type), or nil.
   An explicit :move-type attached via metadata on a custom neighborhood takes precedence
   over a record's default IMoveType."
  [move]
  (or (::move-type (meta move))
      (p/move-type move)))

;; ---------------------------------------------------------------------------
;; Fast vector mutation helpers (using transients)
;; ---------------------------------------------------------------------------

(defn- vec-swap [v ^long i ^long j]
  (let [vi (nth v i)
        vj (nth v j)]
    (assoc v i vj j vi)))

(defn- editable-transient [v]
  (if (instance? IEditableCollection v)
    (transient v)
    (transient (into [] v))))

(defn- vec-reverse-range [v ^long i ^long j]
  (let [t (editable-transient v)]
    (loop [lo i
           hi j]
      (if (< lo hi)
        (let [a (nth t lo)
              b (nth t hi)]
          (assoc! t lo b)
          (assoc! t hi a)
          (recur (inc lo) (dec hi)))
        (persistent! t)))))

(defn- vec-reverse-circular [v ^long i ^long j]
  (if (<= i j)
    (vec-reverse-range v i j)
    (let [n (long (count v))
          len (+ (- n i) (inc j))
          steps (quot len 2)
          t (editable-transient v)]
      (loop [k 0
             lo i
             hi j]
        (if (< k steps)
          (let [a (nth t lo)
                b (nth t hi)
                lo' (let [x (inc lo)] (if (== x n) 0 x))
                hi' (let [x (dec hi)] (if (< x 0) (dec n) x))]
            (assoc! t lo b)
            (assoc! t hi a)
            (recur (inc k) lo' hi'))
          (persistent! t))))))

(defn- vec-insert [v ^long from ^long to]
  (if (== from to)
    v
    (let [elem (nth v from)
          t (editable-transient v)]
      (if (< from to)
        (loop [k from]
          (if (< k to)
            (do (assoc! t k (nth t (inc k)))
                (recur (inc k)))
            (do (assoc! t to elem)
                (persistent! t))))
        (loop [k from]
          (if (> k to)
            (do (assoc! t k (nth t (dec k)))
                (recur (dec k)))
            (do (assoc! t to elem)
                (persistent! t))))))))

;; ---------------------------------------------------------------------------
;; Built-in Move records
;; ---------------------------------------------------------------------------

(defrecord Swap [^long i ^long j]
  p/IMove
  (apply-move [_ sol] (vec-swap sol i j))
  p/IMoveType
  (move-type [_] :swap))

(defrecord TwoOpt [^long i ^long j]
  p/IMove
  (apply-move [_ sol] (vec-reverse-range sol i j))
  p/IMoveType
  (move-type [_] :two-opt))

(defrecord TwoOptCircular [^long i ^long j]
  p/IMove
  (apply-move [_ sol] (vec-reverse-circular sol i j))
  p/IMoveType
  (move-type [_] :two-opt-circular))

(defrecord Insert [^long from ^long to]
  p/IMove
  (apply-move [_ sol] (vec-insert sol from to))
  p/IMoveType
  (move-type [_] :insert))

(defrecord SubsetSwap [add remove]
  p/IMove
  (apply-move [_ sol] (-> sol (disj remove) (conj add)))
  p/IMoveType
  (move-type [_] :subset-swap))

(defrecord SubsetAdd [add]
  p/IMove
  (apply-move [_ sol] (conj sol add))
  p/IMoveType
  (move-type [_] :subset-add))

(defrecord SubsetRemove [remove]
  p/IMove
  (apply-move [_ sol] (disj sol remove))
  p/IMoveType
  (move-type [_] :subset-remove))

(defrecord Assign [k val]
  p/IMove
  (apply-move [_ sol] (assoc sol k val))
  p/IMoveType
  (move-type [_] :assign))

(defrecord PairSwap [k1 k2]
  p/IMove
  (apply-move [_ sol]
    (let [v1 (get sol k1)
          v2 (get sol k2)]
      (assoc sol k1 v2 k2 v1)))
  p/IMoveType
  (move-type [_] :pair-swap))

(defrecord ReplaceMove [sol]
  p/IMove
  (apply-move [_ _] sol)
  p/IMoveType
  (move-type [_] :replace))

;; Internal wrapper move for custom {:apply-move ...} neighborhoods so they compose
;; seamlessly in n/combine and n/combine-uniform while unwrapping cleanly for
;; :score-delta and :tabu.
(deftype BoundMove [move apply-fn]
  p/IMove
  (apply-move [_ sol] (apply-fn move sol))
  p/IMoveType
  (move-type [_] (move-type move))
  p/IUnwrapMove
  (unwrap-move [_] move)
  Object
  (equals [this other]
    (cond
      (identical? this other) true
      (instance? BoundMove other)
      (let [^BoundMove o other]
        (and (identical? apply-fn (.-apply-fn o))
             (= (move-type move) (move-type (.-move o)))
             (Util/equiv move (.-move o))))
      :else false))
  (hashCode [_]
    (unchecked-int
     (+ (* 31 (+ (* 31 (System/identityHashCode apply-fn))
                 (Util/hasheq (move-type move))))
        (Util/hasheq move))))
  (toString [_] (str move)))

;; ---------------------------------------------------------------------------
;; Permutation / Vector Neighborhoods (plain def values)
;; ---------------------------------------------------------------------------

(def swap
  "Swaps two distinct indices i < j in a vector solution.
   Move: (->Swap i j), move-type :swap."
  (reify p/INeighborhood
    (random-move [_ sol]
      (let [n (long (count sol))]
        (when (>= n 2)
          (let [rnd (ThreadLocalRandom/current)
                i (.nextInt rnd n)
                j (.nextInt rnd (dec n))
                j (if (>= j i) (inc j) j)]
            (if (< i j) (Swap. i j) (Swap. j i))))))
    (all-moves [_ sol]
      (let [n (long (count sol))]
        (for [i (range n)
              j (range (inc i) n)]
          (Swap. i j))))
    (num-moves [_ sol]
      (let [n (long (count sol))]
        (quot (* n (dec n)) 2)))))

(def two-opt
  "Reverses contiguous subsequence i..j (inclusive, i < j) in a vector solution.
   Move: (->TwoOpt i j), move-type :two-opt."
  (reify p/INeighborhood
    (random-move [_ sol]
      (let [n (long (count sol))]
        (when (>= n 2)
          (let [rnd (ThreadLocalRandom/current)
                i (.nextInt rnd n)
                j (.nextInt rnd (dec n))
                j (if (>= j i) (inc j) j)]
            (if (< i j) (TwoOpt. i j) (TwoOpt. j i))))))
    (all-moves [_ sol]
      (let [n (long (count sol))]
        (for [i (range n)
              j (range (inc i) n)]
          (TwoOpt. i j))))
    (num-moves [_ sol]
      (let [n (long (count sol))]
        (quot (* n (dec n)) 2)))))

(def two-opt-circular
  "Reverses subsequence i..j (inclusive) in a cyclic vector solution, wrapping
   around the end of the vector when i > j (ideal for TSP tours).
   Move: (->TwoOptCircular i j), move-type :two-opt-circular."
  (reify p/INeighborhood
    (random-move [_ sol]
      (let [n (long (count sol))]
        (when (>= n 2)
          (let [rnd (ThreadLocalRandom/current)
                i (.nextInt rnd n)
                j (.nextInt rnd (dec n))
                j (if (>= j i) (inc j) j)]
            (TwoOptCircular. i j)))))
    (all-moves [_ sol]
      (let [n (long (count sol))]
        (for [i (range n)
              j (range n)
              :when (not= i j)]
          (TwoOptCircular. i j))))
    (num-moves [_ sol]
      (let [n (long (count sol))]
        (* n (dec n))))))

(def insert
  "Removes the element at index `from` and inserts it at index `to` (from != to).
   Move: (->Insert from to), move-type :insert."
  (reify p/INeighborhood
    (random-move [_ sol]
      (let [n (long (count sol))]
        (when (>= n 2)
          (let [rnd (ThreadLocalRandom/current)
                from (.nextInt rnd n)
                to (.nextInt rnd (dec n))
                to (if (>= to from) (inc to) to)]
            (Insert. from to)))))
    (all-moves [_ sol]
      (let [n (long (count sol))]
        (for [from (range n)
              to (range n)
              :when (not= from to)]
          (Insert. from to))))
    (num-moves [_ sol]
      (let [n (long (count sol))]
        (* n (dec n))))))

;; ---------------------------------------------------------------------------
;; Subset Neighborhoods (solutions are Clojure sets #{...})
;; ---------------------------------------------------------------------------

(defn- pick-random-from-set [s]
  ;; Fast random selection from a Clojure set
  (let [n (count s)
        idx (.nextInt (ThreadLocalRandom/current) n)]
    (nth (seq s) idx)))

(defn- count-unselected ^long [domain-vec sol]
  (let [d (long (count domain-vec))]
    (loop [i 0 acc 0]
      (if (< i d)
        (recur (inc i) (if (contains? sol (nth domain-vec i)) acc (inc acc)))
        acc))))

(defn- pick-random-unselected [domain-vec sol ^long u]
  (let [d (long (count domain-vec))]
    (if (>= (* 2 u) d)
      ;; Rejection sampling is O(1) expected when at least half of domain is unselected
      (let [rnd (ThreadLocalRandom/current)]
        (loop []
          (let [cand (nth domain-vec (.nextInt rnd d))]
            (if (contains? sol cand)
              (recur)
              cand))))
      (let [unselected (filterv #(not (contains? sol %)) domain-vec)]
        (nth unselected (.nextInt (ThreadLocalRandom/current) (count unselected)))))))

(defn- distinct-vec [coll]
  (if (set? coll)
    (vec coll)
    (vec (distinct (seq coll)))))

(defn subset-swap
  "Fixed-size subset neighborhood: removes one item from the current set `sol`
   and adds one unselected item from `domain`.
   Move: (->SubsetSwap add remove), move-type :subset-swap."
  [domain]
  (let [domain-vec (distinct-vec domain)]
    (reify p/INeighborhood
      (random-move [_ sol]
        (let [s (long (count sol))
              u (count-unselected domain-vec sol)]
          (when (and (> s 0) (> u 0))
            (SubsetSwap. (pick-random-unselected domain-vec sol u)
                         (pick-random-from-set sol)))))
      (all-moves [_ sol]
        (let [unselected (remove #(contains? sol %) domain-vec)]
          (for [rem sol
                add unselected]
            (SubsetSwap. add rem))))
      (num-moves [_ sol]
        (let [s (long (count sol))
              u (count-unselected domain-vec sol)]
          (* s u))))))

(defn subset-perturbation
  "Variable-size subset neighborhood allowing additions, removals, and single swaps
   within optional {:min-size lo :max-size hi} bounds.
   Moves: (->SubsetAdd add), (->SubsetRemove remove), (->SubsetSwap add remove)."
  ([domain] (subset-perturbation domain {}))
  ([domain {:keys [min-size max-size]}]
   (when (and (some? min-size) (not (integer? min-size)))
     (throw (ex-info ":min-size must be an integer" {:min-size min-size})))
   (when (and (some? max-size) (not (integer? max-size)))
     (throw (ex-info ":max-size must be an integer" {:max-size max-size})))
   (let [domain-vec (distinct-vec domain)
         d (long (count domain-vec))
         lo (long (or min-size 0))
         hi (long (or max-size d))]
     (when (or (< lo 0) (> hi d) (> lo hi))
       (throw (ex-info "Invalid subset size bounds" {:min-size lo :max-size hi :domain-size d})))
     (reify p/INeighborhood
       (random-move [_ sol]
         (let [s (long (count sol))
               u (count-unselected domain-vec sol)
               n-add (if (< s hi) u 0)
               n-rem (if (> s lo) s 0)
               n-swap (if (and (> s 0) (> u 0)) (* s u) 0)
               total (+ n-add n-rem n-swap)]
           (when (> total 0)
             (let [r (.nextLong (ThreadLocalRandom/current) total)]
               (cond
                 (< r n-add)
                 (SubsetAdd. (pick-random-unselected domain-vec sol u))

                 (< r (+ n-add n-rem))
                 (SubsetRemove. (pick-random-from-set sol))

                 :else
                 (SubsetSwap. (pick-random-unselected domain-vec sol u)
                              (pick-random-from-set sol)))))))
       (all-moves [_ sol]
         (let [s (long (count sol))
               unselected (filterv #(not (contains? sol %)) domain-vec)]
           (concat
            (when (< s hi)
              (map #(SubsetAdd. %) unselected))
            (when (> s lo)
              (map #(SubsetRemove. %) sol))
            (when (and (> s 0) (seq unselected))
              (for [rem sol
                    add unselected]
                (SubsetSwap. add rem))))))
       (num-moves [_ sol]
         (let [s (long (count sol))
               u (count-unselected domain-vec sol)
               n-add (if (< s hi) u 0)
               n-rem (if (> s lo) s 0)
               n-swap (if (and (> s 0) (> u 0)) (* s u) 0)]
           (+ n-add n-rem n-swap)))))))

;; ---------------------------------------------------------------------------
;; Discrete Assignment Neighborhoods (maps {k v} or vectors [v0 v1 ...])
;; ---------------------------------------------------------------------------

(defn- sol-keys [sol]
  (if (vector? sol)
    (range (count sol))
    (keys sol)))

(defn- pick-other-val [vals-vec cur-val]
  (let [m (long (count vals-vec))]
    (cond
      (== m 0) nil
      (== m 1) (let [v (nth vals-vec 0)] (when (not= v cur-val) v))
      :else
      (let [rnd (ThreadLocalRandom/current)]
        ;; Check if cur-val is present; pick uniformly among alternatives
        (let [others (filterv #(not= % cur-val) vals-vec)
              oc (count others)]
          (when (> oc 0)
            (nth others (.nextInt rnd oc))))))))

(defn single-assign
  "Changes one key (in a map solution) or index (in a vector solution) to a
   different valid value from its domain.
   `domain-or-fn` may be:
   - a collection/set of values shared by all keys/indices
   - a map {k valid-vals}
   - a function (fn [k] valid-vals)
   Move: (->Assign k new-val), move-type :assign."
  [domain-or-fn]
  (cond
    ;; Uniform collection/set domain
    (and (not (map? domain-or-fn)) (not (fn? domain-or-fn)))
    (let [vals-vec (distinct-vec domain-or-fn)
          m (long (count vals-vec))
          vals-set (set vals-vec)]
      (when (< m 2)
        (throw (ex-info "single-assign domain must contain at least 2 distinct values"
                        {:domain domain-or-fn})))
      (reify p/INeighborhood
        (random-move [_ sol]
          (let [n (long (count sol))]
            (when (> n 0)
              (let [rnd (ThreadLocalRandom/current)
                    ks (if (vector? sol) nil (vec (keys sol)))
                    ;; Fast path when all current values are inside vals-set (all slots have m-1 choices);
                    ;; if any slot has a value outside vals-set (m choices), sample proportional to choice count.
                    out-of-dom? (loop [i 0]
                                  (if (< i n)
                                    (let [k (if ks (nth ks i) i)]
                                      (if (contains? vals-set (get sol k))
                                        (recur (inc i))
                                        true))
                                    false))]
                (if-not out-of-dom?
                  (let [idx (.nextInt rnd n)
                        k (if ks (nth ks idx) idx)
                        cur-v (get sol k)
                        new-v (loop []
                                (let [cand (nth vals-vec (.nextInt rnd m))]
                                  (if (= cand cur-v) (recur) cand)))]
                    (Assign. k new-v))
                  (let [total (long (loop [i 0 acc 0]
                                      (if (< i n)
                                        (let [k (if ks (nth ks i) i)
                                              c (if (contains? vals-set (get sol k)) (dec m) m)]
                                          (recur (inc i) (+ acc c)))
                                        acc)))
                        r (.nextLong rnd total)]
                    (loop [i 0 acc 0]
                      (let [k (if ks (nth ks i) i)
                            cur-v (get sol k)
                            in? (contains? vals-set cur-v)
                            c (if in? (dec m) m)
                            acc' (+ acc c)]
                        (if (< r acc')
                          (let [new-v (if in?
                                        (loop []
                                          (let [cand (nth vals-vec (.nextInt rnd m))]
                                            (if (= cand cur-v) (recur) cand)))
                                        (nth vals-vec (.nextInt rnd m)))]
                            (Assign. k new-v))
                          (recur (inc i) acc'))))))))))
        (all-moves [_ sol]
          (for [k (sol-keys sol)
                :let [cur-v (get sol k)]
                v vals-vec
                :when (not= v cur-v)]
            (Assign. k v)))
        (num-moves [_ sol]
          (reduce (fn [^long acc k]
                    (let [cur-v (get sol k)]
                      (+ acc (if (contains? vals-set cur-v) (dec m) m))))
                  0
                  (sol-keys sol)))))

    ;; Per-key map or function domain
    :else
    (let [dom-fn (if (map? domain-or-fn)
                   (let [pre (into {} (map (fn [[k vs]] [k (distinct-vec vs)])) domain-or-fn)]
                     (fn [k] (get pre k [])))
                   (fn [k] (distinct-vec (domain-or-fn k))))]
      (reify p/INeighborhood
        (random-move [_ sol]
          (let [ks (vec (sol-keys sol))
                n (long (count ks))]
            (when (> n 0)
              ;; Sample uniformly across all (k, new-v) moves
              (let [entries (keep (fn [k]
                                    (let [cur-v (get sol k)
                                          others (filterv #(not= % cur-v) (dom-fn k))
                                          cnt (count others)]
                                      (when (> cnt 0)
                                        [k others cnt])))
                                  ks)
                    total (long (reduce (fn [^long acc [_ _ c]] (+ acc (long c))) 0 entries))]
                (when (> total 0)
                  (let [r (.nextLong (ThreadLocalRandom/current) total)]
                    (loop [es (seq entries)
                           acc 0]
                      (let [[k others c] (first es)
                            acc' (+ acc (long c))]
                        (if (< r acc')
                          (Assign. k (nth others (- r acc)))
                          (recur (next es) acc'))))))))))
        (all-moves [_ sol]
          (for [k (sol-keys sol)
                :let [cur-v (get sol k)]
                v (dom-fn k)
                :when (not= v cur-v)]
            (Assign. k v)))
        (num-moves [_ sol]
          (reduce (fn [^long acc k]
                    (let [cur-v (get sol k)
                          vs (dom-fn k)]
                      (+ acc (count (remove #(= % cur-v) vs)))))
                  0
                  (sol-keys sol)))))))

(def pair-swap
  "Swaps the values at two distinct keys (for a map solution) or indices (for a vector).
   Move: (->PairSwap k1 k2), move-type :pair-swap."
  (reify p/INeighborhood
    (random-move [_ sol]
      (let [n (long (count sol))]
        (when (>= n 2)
          (let [rnd (ThreadLocalRandom/current)
                i (.nextInt rnd n)
                j (.nextInt rnd (dec n))
                j (if (>= j i) (inc j) j)]
            (if (vector? sol)
              (if (< i j) (PairSwap. i j) (PairSwap. j i))
              (let [ks (vec (keys sol))]
                (if (< i j)
                  (PairSwap. (nth ks i) (nth ks j))
                  (PairSwap. (nth ks j) (nth ks i)))))))))
    (all-moves [_ sol]
      (let [ks (if (vector? sol) (vec (range (count sol))) (vec (keys sol)))
            n (count ks)]
        (for [i (range n)
              j (range (inc i) n)]
          (PairSwap. (nth ks i) (nth ks j)))))
    (num-moves [_ sol]
      (let [n (long (count sol))]
        (quot (* n (dec n)) 2)))))

;; ---------------------------------------------------------------------------
;; Normalization of custom map neighborhoods
;; ---------------------------------------------------------------------------

(defn- tag-move-type [move mt]
  (if (or (nil? mt) (nil? move))
    move
    (if (instance? IObj move)
      (vary-meta move assoc ::move-type mt)
      (throw (ex-info (str ":move-type requires move values that support Clojure metadata "
                           "(vectors, maps, sets, lists, or records), got " (type move))
                      {:move move :move-type mt})))))

(defn- wrap-custom-move [move apply-fn mt]
  (when (some? move)
    (let [tagged (tag-move-type move mt)]
      (if apply-fn
        (BoundMove. tagged apply-fn)
        tagged))))

(defn has-random-move?
  "Returns true if the neighborhood (built-in or map) supports generating random moves."
  [neigh]
  (cond
    (nil? neigh) false
    (satisfies? p/INeighborhood neigh)
    (boolean (get (meta neigh) ::has-random-move true))
    (map? neigh)
    (boolean (or (:random-move neigh) (:random-neighbor neigh)))
    :else false))

(defn has-all-moves?
  "Returns true if the neighborhood (built-in or map) supports enumerating all moves."
  [neigh]
  (cond
    (nil? neigh) false
    (satisfies? p/INeighborhood neigh)
    (boolean (get (meta neigh) ::has-all-moves true))
    (map? neigh)
    (boolean (or (:all-moves neigh) (:all-neighbors neigh)))
    :else false))

(defn normalize-neighborhood
  "Normalizes a built-in INeighborhood or custom neighborhood map into an INeighborhood
   whose moves implement IMove."
  [neigh]
  (cond
    (satisfies? p/INeighborhood neigh)
    neigh

    (map? neigh)
    (let [{:keys [random-move all-moves apply-move num-moves move-type
                  random-neighbor all-neighbors]} neigh
          move-based? (or random-move all-moves apply-move)
          neighbor-based? (or random-neighbor all-neighbors)]
      (when (and move-based? neighbor-based?)
        (throw (ex-info "Neighborhood map cannot mix move-based (:random-move/:all-moves/:apply-move) and neighbor-based (:random-neighbor/:all-neighbors) keys"
                        {:keys (keys neigh)})))
      (when-not (or move-based? neighbor-based?)
        (throw (ex-info "Neighborhood map must provide :random-move/:all-moves or :random-neighbor/:all-neighbors"
                        {:keys (keys neigh)})))
      (if neighbor-based?
        (with-meta
          (reify p/INeighborhood
            (random-move [_ sol]
              (when-not random-neighbor
                (throw (ex-info "Neighborhood does not define :random-neighbor" {:neighborhood neigh})))
              (let [nb (random-neighbor sol)]
                (when (some? nb)
                  (ReplaceMove. nb))))
            (all-moves [_ sol]
              (when-not all-neighbors
                (throw (ex-info "Neighborhood does not define :all-neighbors" {:neighborhood neigh})))
              (map #(ReplaceMove. %) (all-neighbors sol)))
            (num-moves [_ sol]
              (or (when num-moves
                    (when-let [c (num-moves sol)]
                      (long c)))
                  (when all-neighbors
                    (long (count (all-neighbors sol)))))))
          {::has-random-move (boolean random-neighbor)
           ::has-all-moves (boolean all-neighbors)
           ::has-num-moves (boolean (or num-moves all-neighbors))})
        ;; Move-based custom map
        (with-meta
          (reify p/INeighborhood
            (random-move [_ sol]
              (when-not random-move
                (throw (ex-info "Neighborhood does not define :random-move" {:neighborhood neigh})))
              (wrap-custom-move (random-move sol) apply-move move-type))
            (all-moves [_ sol]
              (when-not all-moves
                (throw (ex-info "Neighborhood does not define :all-moves" {:neighborhood neigh})))
              (map #(wrap-custom-move % apply-move move-type) (all-moves sol)))
            (num-moves [_ sol]
              (or (when num-moves
                    (when-let [c (num-moves sol)]
                      (long c)))
                  (when all-moves
                    (long (count (all-moves sol)))))))
          {::has-random-move (boolean random-move)
           ::has-all-moves (boolean all-moves)
           ::has-num-moves (boolean (or num-moves all-moves))})))

    :else
    (throw (ex-info "Invalid neighborhood: expected built-in neighborhood or map"
                    {:neighborhood neigh}))))

;; ---------------------------------------------------------------------------
;; Combinators
;; ---------------------------------------------------------------------------

(defn has-num-moves?
  "Returns true if the neighborhood supports counting moves (:num-moves or :all-moves)."
  [neigh]
  (cond
    (nil? neigh) false
    (satisfies? p/INeighborhood neigh)
    (boolean (get (meta neigh) ::has-num-moves true))
    (map? neigh)
    (boolean (or (:num-moves neigh) (:all-moves neigh) (:all-neighbors neigh)))
    :else false))

(defn combine
  "Combines multiple neighborhoods into one.
   Accepts either:
   - a sequential collection [n1 n2 ...] (equal probability per sub-neighborhood)
   - a map {n1 w1, n2 w2, ...} (weighted random selection)
   When a chosen sub-neighborhood has no moves for the current solution, resamples
   proportionally among the remaining sub-neighborhoods.
   Works with built-in neighborhoods, custom move-based maps, and quick neighbor maps."
  [coll-or-map]
  (let [weighted? (map? coll-or-map)
        pairs (if weighted?
                (mapv (fn [[n w]]
                        (when-not (number? w)
                          (throw (ex-info "Neighborhood weights in combine must be numbers" {:weight w})))
                        (let [dw (double w)]
                          (when (or (Double/isNaN dw) (Double/isInfinite dw) (<= dw 0.0))
                            (throw (ex-info "Neighborhood weights in combine must be finite and > 0" {:weight w})))
                          [(normalize-neighborhood n) dw]))
                      coll-or-map)
                (mapv (fn [n] [(normalize-neighborhood n) 1.0]) coll-or-map))
        k (count pairs)]
    (when (zero? k)
      (throw (ex-info "combine requires at least one neighborhood" {})))
    (let [neighs (mapv first pairs)
          raw-weights (double-array (map second pairs))
          max-w (double (reduce (fn [^double m [_ ^double w]] (if (> w m) w m)) 0.0 pairs))
          ;; Rescale weights by max-w to prevent double overflow
          weights (double-array (map (fn [[_ ^double w]] (/ w max-w)) pairs))
          total-w (double (areduce weights i ret 0.0 (+ ret (aget weights i))))
          all-rand? (every? has-random-move? neighs)
          all-enum? (every? has-all-moves? neighs)
          all-cnt? (every? has-num-moves? neighs)]
      (with-meta
        (reify p/INeighborhood
          (random-move [_ sol]
            (let [rnd (ThreadLocalRandom/current)
                  first-idx (if weighted?
                              (let [r (* (.nextDouble rnd) total-w)]
                                (loop [i 0 acc 0.0]
                                  (let [acc' (+ acc (aget weights i))]
                                    (if (or (< r acc') (== i (dec k)))
                                      i
                                      (recur (inc i) acc')))))
                              (.nextInt rnd k))]
              (if-let [m (p/random-move (nth neighs first-idx) sol)]
                m
                ;; Resample proportionally among remaining sub-neighborhoods.
                ;; Uses a boolean-array (supports arbitrary k > 64) and rescales
                ;; remaining weights dynamically so extreme weight ratios (e.g. 1e18:1)
                ;; never cancel out to 0.0.
                (let [excluded (boolean-array k)]
                  (aset excluded first-idx true)
                  (loop [rem-count (dec k)]
                    (when (> rem-count 0)
                      (let [rem-max (double
                                     (loop [i 0 m 0.0]
                                       (if (< i k)
                                         (if (aget excluded i)
                                           (recur (inc i) m)
                                           (let [w (aget raw-weights i)]
                                             (recur (inc i) (if (> w m) w m))))
                                         m)))
                            rem-total (double
                                       (loop [i 0 s 0.0]
                                         (if (< i k)
                                           (if (aget excluded i)
                                             (recur (inc i) s)
                                             (recur (inc i) (+ s (/ (aget raw-weights i) rem-max))))
                                           s)))
                            r (* (.nextDouble rnd) rem-total)
                            chosen (loop [i 0 acc 0.0 last-valid -1]
                                     (if (< i k)
                                       (if (aget excluded i)
                                         (recur (inc i) acc last-valid)
                                         (let [acc' (+ acc (/ (aget raw-weights i) rem-max))]
                                           (if (< r acc')
                                             i
                                             (recur (inc i) acc' i))))
                                       last-valid))]
                        (when (>= chosen 0)
                          (if-let [m2 (p/random-move (nth neighs chosen) sol)]
                            m2
                            (do
                              (aset excluded chosen true)
                              (recur (dec rem-count))))))))))))
          (all-moves [_ sol]
            (mapcat #(p/all-moves % sol) neighs))
          (num-moves [_ sol]
            (let [counts (mapv (fn [nb]
                                 (or (p/num-moves nb sol)
                                     (when (has-all-moves? nb)
                                       (long (count (p/all-moves nb sol))))))
                               neighs)]
              (when (every? some? counts)
                (reduce + 0 counts)))))
        {::has-random-move all-rand?
         ::has-all-moves all-enum?
         ::has-num-moves (every? #(or (has-num-moves? %) (has-all-moves? %)) neighs)}))))

(defn combine-uniform
  "Combines multiple neighborhoods so every individual move across the union is
   chosen with exact uniform probability (assuming each sub-neighborhood samples
   uniformly from its own moves), using each neighborhood's move count (:num-moves
   or :all-moves). Validates upfront that every sub-neighborhood supports counting."
  [neighs-coll]
  (let [neighs (mapv normalize-neighborhood neighs-coll)
        k (count neighs)]
    (when (zero? k)
      (throw (ex-info "combine-uniform requires at least one neighborhood" {})))
    (doseq [[idx nb] (map-indexed vector neighs)]
      (when-not (or (has-num-moves? nb) (has-all-moves? nb))
        (throw (ex-info "combine-uniform requires each sub-neighborhood to support :num-moves, :all-moves, or :all-neighbors"
                        {:index idx}))))
    (let [all-rand? (every? has-random-move? neighs)
          all-enum? (every? has-all-moves? neighs)
          safe-count (fn [nb sol idx]
                       (or (p/num-moves nb sol)
                           (when (has-all-moves? nb)
                             (long (count (p/all-moves nb sol))))
                           (throw (ex-info "combine-uniform requires each sub-neighborhood to support :num-moves or :all-moves"
                                           {:index idx}))))]
      (with-meta
        (reify p/INeighborhood
          (random-move [_ sol]
            (let [counts (long-array k)]
              (loop [i 0 total 0]
                (if (< i k)
                  (let [lc (long (safe-count (nth neighs i) sol i))]
                    (aset counts i lc)
                    (recur (inc i) (+ total lc)))
                  (when (> total 0)
                    (let [r (.nextLong (ThreadLocalRandom/current) total)]
                      (loop [i 0 acc 0]
                        (let [acc' (+ acc (aget counts i))]
                          (if (< r acc')
                            (p/random-move (nth neighs i) sol)
                            (recur (inc i) acc'))))))))))
          (all-moves [_ sol]
            (mapcat #(p/all-moves % sol) neighs))
          (num-moves [_ sol]
            (let [counts (mapv (fn [idx nb] (safe-count nb sol idx)) (range k) neighs)]
              (reduce + 0 counts))))
        {::has-random-move all-rand?
         ::has-all-moves all-enum?
         ::has-num-moves true}))))
