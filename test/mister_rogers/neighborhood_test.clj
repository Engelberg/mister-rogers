(ns mister-rogers.neighborhood-test
  (:require [clojure.test :refer [deftest is testing]]
            [mister-rogers.neighborhood :as n]
            [mister-rogers.protocols :as p]
            [mister-rogers.random :as rng]))

(deftest random-utils-test
  (testing "uniform bounds"
    (dotimes [_ 100]
      (let [x (rng/uniform 5 10)]
        (is (<= 5 x 9)))
      (let [y (rng/uniform 4)]
        (is (<= 0 y 3)))))
  (testing "shuffle and sample"
    (let [s (rng/shuffle (range 20))]
      (is (vector? s))
      (is (= (set (range 20)) (set s))))
    (let [samp (rng/sample 5 (range 20))]
      (is (= 5 (count samp)))
      (is (= 5 (count (set samp))))
      (is (every? #(<= 0 % 19) samp))))
  (testing "weighted"
    (let [counts (frequencies (repeatedly 2000 #(rng/weighted {:a 9 :b 1})))]
      (is (> (:a counts 0) (* 4 (:b counts 0))))))
  (testing "geometric"
    (is (= 1 (rng/geometric 1.0)))
    (is (every? pos? (repeatedly 50 #(rng/geometric 0.5))))))

(deftest permutation-neighborhoods-test
  (testing "n/swap"
    (let [v [10 20 30 40]
          moves (vec (p/all-moves n/swap v))]
      (is (= 6 (p/num-moves n/swap v) (count moves)))
      (is (every? #(= :swap (n/move-type %)) moves))
      (is (every? #(< (:i %) (:j %)) moves))
      (is (= [30 20 10 40] (p/apply-move (n/->Swap 0 2) v)))
      (is (= [30 20 10 40] (n/apply-move (n/->Swap 0 2) v)))
      (dotimes [_ 20]
        (let [m (p/random-move n/swap v)]
          (is (< (:i m) (:j m)))
          (is (= (set v) (set (p/apply-move m v)))))))
    (is (nil? (p/random-move n/swap [1])))
    (is (= 0 (p/num-moves n/swap [1]))))

  (testing "n/two-opt"
    (let [v [0 1 2 3 4]]
      (is (= 10 (p/num-moves n/two-opt v) (count (p/all-moves n/two-opt v))))
      (is (= :two-opt (n/move-type (n/->TwoOpt 1 3))))
      (is (= [0 3 2 1 4] (p/apply-move (n/->TwoOpt 1 3) v)))
      (is (= [4 3 2 1 0] (p/apply-move (n/->TwoOpt 0 4) v)))))

  (testing "n/two-opt-circular"
    (let [v [0 1 2 3 4]]
      (is (= 20 (p/num-moves n/two-opt-circular v) (count (p/all-moves n/two-opt-circular v))))
      (is (= :two-opt-circular (n/move-type (n/->TwoOptCircular 3 1))))
      ;; Non-wrapping case
      (is (= [0 3 2 1 4] (p/apply-move (n/->TwoOptCircular 1 3) v)))
      ;; Even wrap-around: indices [3 4 0 1] reversed -> [1 0 4 3]
      (is (= [4 3 2 1 0] (p/apply-move (n/->TwoOptCircular 3 1) v)))
      ;; Odd wrap-around: indices [4 0 1] reversed -> [1 0 4]
      (is (= [0 4 2 3 1] (p/apply-move (n/->TwoOptCircular 4 1) v)))))

  (testing "n/insert"
    (let [v [:a :b :c :d :e]]
      (is (= 20 (p/num-moves n/insert v) (count (p/all-moves n/insert v))))
      (is (= :insert (n/move-type (n/->Insert 1 3))))
      (is (= [:a :c :d :b :e] (p/apply-move (n/->Insert 1 3) v)))
      (is (= [:a :d :b :c :e] (p/apply-move (n/->Insert 3 1) v))))))

(deftest subset-neighborhoods-test
  (testing "n/subset-swap"
    (let [nb (n/subset-swap #{:a :b :c :d :e})
          sol #{:a :c}
          moves (vec (p/all-moves nb sol))]
      (is (= 6 (p/num-moves nb sol) (count moves)))
      (is (every? #(= :subset-swap (n/move-type %)) moves))
      (doseq [m moves]
        (let [s' (p/apply-move m sol)]
          (is (= 2 (count s')))
          (is (not= sol s'))))
      ;; Edge case: full set or empty set has no swap moves
      (is (nil? (p/random-move nb #{:a :b :c :d :e})))
      (is (nil? (p/random-move nb #{})))))

  (testing "n/subset-perturbation"
    (let [nb (n/subset-perturbation (range 5) {:min-size 2 :max-size 3})
          sol #{0 1}]
      ;; At min-size 2: 3 adds + 0 removes + 6 swaps = 9
      (is (= 9 (p/num-moves nb sol) (count (p/all-moves nb sol))))
      (is (every? #(<= 2 (count (p/apply-move % sol)) 3) (p/all-moves nb sol)))
      (let [sol3 #{0 1 2}]
        ;; At max-size 3: 0 adds + 3 removes + 6 swaps = 9
        (is (= 9 (p/num-moves nb sol3) (count (p/all-moves nb sol3))))
        (is (every? #(<= 2 (count (p/apply-move % sol3)) 3) (p/all-moves nb sol3)))))))

(deftest assignment-neighborhoods-test
  (testing "n/single-assign on vectors and maps"
    (let [nb (n/single-assign [:r :g :b])
          v [:r :g :b :r]]
      (is (= 8 (p/num-moves nb v) (count (p/all-moves nb v))))
      (is (every? #(not= (p/apply-move % v) v) (p/all-moves nb v)))
      (dotimes [_ 20]
        (let [m (p/random-move nb v)]
          (is (= :assign (n/move-type m)))
          (is (not= (p/apply-move m v) v)))))
    (let [nb (n/single-assign {:a [1 2] :b [10 20 30]})
          sol {:a 1 :b 20}]
      (is (= 3 (p/num-moves nb sol) (count (p/all-moves nb sol))))
      (is (= #{{:a 2 :b 20} {:a 1 :b 10} {:a 1 :b 30}}
             (set (map #(p/apply-move % sol) (p/all-moves nb sol))))))
    (let [nb (n/single-assign (fn [k] (if (= k :a) [:x :y] [:p :q :r])))
          sol {:a :x :b :q}]
      (is (= 3 (p/num-moves nb sol) (count (p/all-moves nb sol))))))

  (testing "n/pair-swap on vectors and maps"
    (let [m {:a 1 :b 2 :c 3}]
      (is (= 3 (p/num-moves n/pair-swap m) (count (p/all-moves n/pair-swap m))))
      (is (= {:a 3 :b 2 :c 1} (p/apply-move (n/->PairSwap :a :c) m))))
    (let [v [10 20 30]]
      (is (= 3 (p/num-moves n/pair-swap v) (count (p/all-moves n/pair-swap v))))
      (is (= [30 20 10] (p/apply-move (n/->PairSwap 0 2) v))))))

(deftest combine-and-custom-neighborhoods-test
  (testing "n/combine with built-in neighborhoods"
    (let [c (n/combine [n/swap n/insert])
          v [0 1 2 3]]
      ;; swap: 6, insert: 12 -> total 18
      (is (= 18 (p/num-moves c v) (count (p/all-moves c v))))
      (let [types (frequencies (repeatedly 1000 #(n/move-type (p/random-move c v))))]
        ;; Should be roughly 50/50
        (is (< 350 (:swap types 0) 650))
        (is (< 350 (:insert types 0) 650)))))

  (testing "n/combine-uniform samples proportional to move counts"
    ;; For v of length 4: swap has 6 moves, insert has 12 moves -> 1/3 swap, 2/3 insert
    (let [cu (n/combine-uniform [n/swap n/insert])
          v [0 1 2 3]
          types (frequencies (repeatedly 3000 #(n/move-type (p/random-move cu v))))]
      (is (< 800 (:swap types 0) 1200))
      (is (< 1800 (:insert types 0) 2200))))

  (testing "n/combine works with custom move-based and neighbor-based maps"
    (let [custom-move {:move-type   :reverse-all
                       :random-move (fn [_] [:rev])
                       :all-moves   (fn [_] [[:rev]])
                       :apply-move  (fn [_ v] (vec (reverse v)))}
          quick-nb    {:random-neighbor (fn [v] (conj (subvec v 1) (first v)))
                       :all-neighbors   (fn [v] [(conj (subvec v 1) (first v))])}
          combined (n/combine [n/swap custom-move quick-nb])
          v [1 2 3]]
      ;; 3 swaps + 1 custom + 1 quick = 5
      (is (= 5 (p/num-moves combined v) (count (p/all-moves combined v))))
      (let [results (set (map #(p/apply-move % v) (p/all-moves combined v)))]
        (is (contains? results [3 2 1]))
        (is (contains? results [2 3 1]))
        (is (contains? results [2 1 3])))
      ;; Verify :move-type metadata rides on unwrapped custom move
      (let [m (p/random-move (n/normalize-neighborhood custom-move) v)]
        (is (= :reverse-all (n/move-type (p/unwrap-move m))))
        (is (= [:rev] (p/unwrap-move m))))))

  (testing ":move-type with non-IObj throws clear error"
    (let [bad (n/normalize-neighborhood
               {:move-type   :bad-int
                :random-move (fn [_] 42)
                :apply-move  (fn [i v] (update v i inc))})]
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"metadata"
                            (p/random-move bad [0]))))))
