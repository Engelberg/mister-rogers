(ns keyboard-layout
  "Quadratic Assignment Problem (QAP): Custom 30-Key Ergonomic Keyboard Layout.
   Why SAT/CP (rolling-stones) struggles here:
   Minimizing sum_{i,j} flow[i,j] * effort[slot(i), slot(j)] is a quadratic
   objective over 30! permutations. Exact solvers stall around n ~ 20-25, while
   Tabu Search and Parallel Tempering with O(n) swap deltas find near-optimal
   layouts in under a second.

   Showcases:
   - Built-in n/swap neighborhood
   - O(n) QAP :score-delta
   - Fast directed :tabu {:record ... :check ...} with randomized tenure [8 14]
     (Taillard's Robust Tabu Search)"
  (:require [mister-rogers.core :as mr]
            [mister-rogers.neighborhood :as n]
            [mister-rogers.random :as rng]))

;; 30 keys arranged in 3 rows x 10 columns (30 slots)
(def keys-30
  [\q \w \e \r \t \y \u \i \o \p
   \a \s \d \f \g \h \j \k \l \;
   \z \x \c \v \b \n \m \, \. \/])

;; Per-slot ergonomic base effort (home row lowest, corners highest)
(def slot-effort
  [3.0 2.0 1.8 2.0 2.6  2.6 2.0 1.8 2.0 3.0
   1.4 1.0 0.9 0.8 1.6  1.6 0.8 0.9 1.0 1.4
   3.2 2.6 2.2 1.8 3.0  2.2 1.8 2.2 2.6 3.2])

;; Representative English letter + bigram frequency sample
(def sample-corpus
  (str "the quick brown fox jumps over the lazy dog and in the end it is the "
       "simplicity of local neighborhood search that makes solving large "
       "combinatorial optimization problems practical in clojure without waiting "
       "for exact proofs of optimality when good solutions are needed quickly "
       "to design ergonomic keyboard layouts for everyday programming and writing"))

;; Finger assignment for columns 0..9 (0=L-pinky..3=L-index, 4=R-index..7=R-pinky)
(def col->finger [0 1 2 3 3  4 4 5 6 7])

(defn slot-pair-cost
  "Finger-aware ergonomic bigram cost between two distinct keyboard slots s1 and s2:
   - Opposite hands: low alternation cost (0.5)
   - Same finger (SFB): steep penalty (4.0 + 2.0 * euclid)
   - Same hand, different fingers, 2 rows apart (scissor): awkward penalty (3.0)
   - Same hand, different fingers, 0-1 rows apart (roll): low cost (0.8 + 0.5 * row-diff)"
  ^double [^long s1 ^long s2]
  (let [r1 (quot s1 10) c1 (rem s1 10) hand1 (< c1 5) f1 (long (col->finger c1))
        r2 (quot s2 10) c2 (rem s2 10) hand2 (< c2 5) f2 (long (col->finger c2))
        row-diff (Math/abs (- r1 r2))]
    (cond
      (not= hand1 hand2) 0.5
      (== f1 f2)         (let [euclid (Math/sqrt (+ (double (* row-diff row-diff))
                                                    (double (* (- c1 c2) (- c1 c2)))))]
                           (+ 4.0 (* 2.0 euclid)))
      (== row-diff 2)    3.0
      :else              (+ 0.8 (* 0.5 row-diff)))))

(defn build-qap-data []
  (let [n (count keys-30)
        char->idx (zipmap keys-30 (range n))
        ;; Single-key frequency vector
        unigram (double-array n)
        ;; Symmetric bigram co-occurrence matrix
        ^"[[D" flow (make-array Double/TYPE n n)
        ;; Pairwise finger-aware transition cost between slots
        ^"[[D" dist (make-array Double/TYPE n n)
        chars (filter char->idx sample-corpus)]
    (doseq [c chars]
      (let [idx (int (char->idx c))]
        (aset unigram idx (+ (aget unigram idx) 1.0))))
    (doseq [[c1 c2] (partition 2 1 chars)]
      (let [a (int (char->idx c1))
            b (int (char->idx c2))]
        (when (not= a b)
          (let [row-a ^doubles (aget flow a)
                row-b ^doubles (aget flow b)]
            (aset row-a b (+ (aget row-a b) 1.0))
            (aset row-b a (+ (aget row-b a) 1.0))))))
    (dotimes [s1 n]
      (let [row ^doubles (aget dist s1)]
        (dotimes [s2 n]
          (aset row s2 (if (== s1 s2) 0.0 (slot-pair-cost s1 s2))))))
    {:n n
     :keys keys-30
     :effort (double-array slot-effort)
     :unigram unigram
     :flow flow
     :dist dist}))

(defn layout-score
  "layout is a vector of length 30 where (layout slot) = key-index placed at `slot`."
  [{:keys [n ^doubles effort ^doubles unigram ^"[[D" flow ^"[[D" dist]}]
  (let [n (int n)]
    (fn [layout]
      (let [uni-cost (loop [s 0 acc 0.0]
                       (if (< s n)
                         (let [k (int (nth layout s))]
                           (recur (inc s) (+ acc (* (aget unigram k) (aget effort s)))))
                         acc))
            bi-cost (loop [s1 0 acc 0.0]
                      (if (< s1 n)
                        (let [k1 (int (nth layout s1))
                              f-row ^doubles (aget flow k1)
                              d-row ^doubles (aget dist s1)
                              inner (loop [s2 (inc s1) sub 0.0]
                                      (if (< s2 n)
                                        (let [k2 (int (nth layout s2))]
                                          (recur (inc s2) (+ sub (* (aget f-row k2) (aget d-row s2)))))
                                        sub))]
                          (recur (inc s1) (+ acc inner)))
                        acc))]
        (+ uni-cost bi-cost)))))

(defn layout-score-delta
  "O(n) incremental QAP delta for swapping slots i and j."
  [{:keys [n ^doubles effort ^doubles unigram ^"[[D" flow ^"[[D" dist]}]
  (let [n (int n)]
    (fn [{:keys [i j]} layout ^double cur-cost]
      (let [i (int i)
            j (int j)
            ki (int (nth layout i))
            kj (int (nth layout j))
            ;; Unigram delta
            d-uni (- (+ (* (aget unigram ki) (aget effort j))
                        (* (aget unigram kj) (aget effort i)))
                     (+ (* (aget unigram ki) (aget effort i))
                        (* (aget unigram kj) (aget effort j))))
            ;; Bigram delta across all other slots s != i, j
            fi ^doubles (aget flow ki)
            fj ^doubles (aget flow kj)
            di ^doubles (aget dist i)
            dj ^doubles (aget dist j)
            d-bi (loop [s 0 acc 0.0]
                   (if (< s n)
                     (if (or (== s i) (== s j))
                       (recur (inc s) acc)
                       (let [ks (int (nth layout s))
                             old-term (+ (* (aget fi ks) (aget di s))
                                         (* (aget fj ks) (aget dj s)))
                             new-term (+ (* (aget fi ks) (aget dj s))
                                         (* (aget fj ks) (aget di s)))]
                         (recur (inc s) (+ acc (- new-term old-term)))))
                     acc))]
        (+ cur-cost d-uni d-bi)))))

(defn make-keyboard-problem [data]
  {:goal        :minimize
   :init        (fn [] (rng/shuffle (range (:n data))))
   :score       (layout-score data)
   :score-delta (layout-score-delta data)})

(defn format-layout [layout]
  (->> (map keys-30 layout)
       (partition 10)
       (map #(apply str (interpose \space %)))))

(def dvorak-keys
  [\/ \, \. \p \y \f \g \c \r \l
   \a \o \e \u \i \d \h \t \n \s
   \; \q \j \k \x \b \m \w \v \z])

(def colemak-keys
  [\q \w \f \p \g \j \l \u \y \;
   \a \r \s \t \d \h \n \e \i \o
   \z \x \c \v \b \k \m \, \. \/])

(defn demo
  "Compares QWERTY, Dvorak, and Colemak against Robust Tabu Search and Parallel Tempering."
  ([] (demo 1.5))
  ([seconds]
   (let [data (build-qap-data)
         prob (make-keyboard-problem data)
         char->idx (zipmap keys-30 (range 30))
         score-fn (:score prob)
         qwerty-score (score-fn (vec (range 30)))
         dvorak-score (score-fn (mapv char->idx dvorak-keys))
         colemak-score (score-fn (mapv char->idx colemak-keys))
         cmp (mr/compare-strategies
              prob
              {:neighborhood n/swap
               :strategies
               {:tabu-robust {:strategy  :tabu
                              :tabu-size [8 14]
                              :tabu      {:record (fn [{:keys [i j]} prev] [[(prev i) i] [(prev j) j]])
                                          :check  (fn [{:keys [i j]} cur]  [[(cur i) j]  [(cur j) i]])}}
                :pt          {:strategy :parallel-tempering
                              :replicas 8}}
               :stop {:max-runtime seconds}
               :runs 2})]
     (let [tabu-score (get-in cmp [:tabu-robust :best-score])
           pt-score   (get-in cmp [:pt :best-score])
           best-sol   (if (<= tabu-score pt-score)
                        (get-in cmp [:tabu-robust :best-solution])
                        (get-in cmp [:pt :best-solution]))]
       {:qwerty-score  qwerty-score
        :dvorak-score  dvorak-score
        :colemak-score colemak-score
        :tabu-score    tabu-score
        :pt-score      pt-score
        :best-layout   (format-layout best-sol)}))))
