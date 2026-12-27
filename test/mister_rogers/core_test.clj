(ns mister-rogers.core-test
  (:require [clojure.test :refer [deftest is testing]]
            [mister-rogers.core :as mr]
            [mister-rogers.neighborhood :as n]
            [mister-rogers.random :as rng]))

;; ---------------------------------------------------------------------------
;; Shared test problems
;; ---------------------------------------------------------------------------

(def durations [23 17 41 12 35 28 19 44 9 31 27 15 38 22 14])

(defn imbalance [assignment]
  (let [totals (reduce-kv (fn [acc idx team]
                            (update acc team + (durations idx)))
                          [0 0 0]
                          assignment)]
    (- (apply max totals) (apply min totals))))

(def partition-problem
  {:goal  :minimize
   :init  (fn [] (mapv (fn [_] (rng/uniform 0 3)) durations))
   :score imbalance})

;; Small 8-city circle TSP: optimal tour visits cities in cyclic order, length = 8 * chord
(defn make-circle-tsp [num-cities]
  (let [coords (mapv (fn [i]
                       (let [theta (* 2.0 Math/PI (/ (double i) num-cities))]
                         [(Math/cos theta) (Math/sin theta)]))
                     (range num-cities))
        dist (vec (for [i (range num-cities)]
                    (vec (for [j (range num-cities)]
                           (let [[x1 y1] (coords i)
                                 [x2 y2] (coords j)
                                 dx (- x1 x2)
                                 dy (- y1 y2)]
                             (Math/sqrt (+ (* dx dx) (* dy dy))))))))
        tour-len (fn [tour]
                   (let [m (count tour)]
                     (reduce (fn [^double acc k]
                               (+ acc (double (get-in dist [(tour k) (tour (rem (inc k) m))]))))
                             0.0
                             (range m))))
        delta-len (fn [move tour cur-len]
                    (when (= :two-opt-circular (n/move-type move))
                      (let [{:keys [i j]} move
                            m (count tour)]
                        (if (or (== (rem (inc j) m) i) (== (rem (+ 2 j) m) i))
                          cur-len
                          (let [before (tour (rem (+ m (dec i)) m))
                                first- (tour i)
                                last-  (tour j)
                                after  (tour (rem (inc j) m))]
                            (+ (- (double cur-len)
                                  (double (get-in dist [before first-]))
                                  (double (get-in dist [last- after])))
                               (double (get-in dist [before last-]))
                               (double (get-in dist [first- after]))))))))]
    {:dist dist
     :optimal (* num-cities (get-in dist [0 1]))
     :problem {:goal        :minimize
               :init        (fn [] (rng/shuffle (range num-cities)))
               :score       tour-len
               :score-delta delta-len}}))

;; ---------------------------------------------------------------------------
;; Core tests
;; ---------------------------------------------------------------------------

(deftest quickstart-partition-and-exact-integer-score-test
  (let [res (mr/optimize partition-problem
                         {:strategy     :parallel-tempering
                          :replicas     4
                          :neighborhood (n/combine [(n/single-assign [0 1 2]) n/pair-swap])
                          :stop         {:max-runtime  [2 :seconds]
                                         :target-score 0}})]
    (is (= :done (:status res)))
    (is (integer? (:score res)))
    (is (= 0 (:score res)))
    (is (= 0 (imbalance (:solution res))))
    (is (not (contains? res :valid?)))
    (is (not (contains? res :penalties)))
    (is (vector? (:history res)))
    (is (pos? (count (:history res))))
    (is (every? #(and (contains? % :solution)
                      (contains? % :score)
                      (contains? % :runtime-ms)
                      (contains? % :delta-ms)
                      (contains? % :step)
                      (contains? % :timestamp))
                (:history res)))
    (is (= (:score res) (:score (peek (:history res)))))
    ;; Stopped rapidly on :target-score (well under 2 seconds)
    (is (< (:runtime-ms res) 1000)))

  (testing ":history? false omits history"
    (let [res (mr/optimize partition-problem
                           {:neighborhood (n/single-assign [0 1 2])
                            :history?     false
                            :stop         {:max-steps 50}})]
      (is (not (contains? res :history)))
      (is (some? (:solution res))))))

(deftest fixed-init-data-test
  (let [start-vec [0 0 0 0 0 0 0 0 0 0 0 0 0 0 0]
        res (mr/optimize (assoc partition-problem :init start-vec)
                         {:strategy     :steepest-descent
                          :neighborhood (n/single-assign [0 1 2])})]
    (is (= start-vec (:solution (first (:history res)))))
    (is (< (:score res) (imbalance start-vec)))))

(deftest all-strategies-test
  (let [{:keys [problem optimal]} (make-circle-tsp 10)]
    (testing ":random-descent"
      (let [res (mr/optimize problem
                             {:strategy     :random-descent
                              :neighborhood n/two-opt-circular
                              :stop         {:max-steps 2000}})]
        (is (= :done (:status res)))
        (is (<= (:score res) (+ optimal 1e-6)))))

    (testing ":steepest-descent terminates naturally without :stop"
      (let [res (mr/optimize problem
                             {:strategy     :steepest-descent
                              :neighborhood n/two-opt-circular})]
        (is (= :done (:status res)))
        (is (<= (:score res) (+ optimal 1e-6)))))

    (testing ":metropolis with auto-calibrated temp"
      (let [res (mr/optimize problem
                             {:strategy     :metropolis
                              :neighborhood n/two-opt-circular
                              :stop         {:max-steps 2000}})]
        (is (= :done (:status res)))
        (is (pos? (get-in res [:calibrated-temps :temp])))
        (is (some? (:solution res)))))

    (testing ":simulated-annealing with auto-calibrated temps"
      (let [res (mr/optimize problem
                             {:strategy     :simulated-annealing
                              :neighborhood n/two-opt-circular
                              :stop         {:max-steps 4000}})]
        (is (= :done (:status res)))
        (is (pos? (get-in res [:calibrated-temps :min-temp])))
        (is (<= (:score res) (+ optimal 1e-6)))))

    (testing ":parallel-tempering with auto-calibrated temps and no Solution.copy aliasing"
      (let [res (mr/optimize problem
                             {:strategy     :parallel-tempering
                              :neighborhood n/two-opt-circular
                              :replicas     4
                              :stop         {:max-runtime 0.5
                                             :target-score (+ optimal 1e-6)}})]
        (is (= :done (:status res)))
        (is (pos? (get-in res [:calibrated-temps :min-temp])))
        (is (< (get-in res [:calibrated-temps :min-temp])
               (get-in res [:calibrated-temps :max-temp])))
        ;; Verify best solution wasn't mutated by replica moves (exact match with score)
        (is (< (Math/abs (- ((:score problem) (:solution res)) (:score res))) 1e-9))
        (is (<= (:score res) (+ optimal 1e-6)))))

    (testing ":vnd terminates naturally without :stop"
      (let [res (mr/optimize problem
                             {:strategy      :vnd
                              :neighborhoods [n/swap n/insert n/two-opt-circular]})]
        (is (= :done (:status res)))
        (is (<= (:score res) (+ optimal 1e-6)))))

    (testing ":vns with shaking and inherited neighborhood"
      (let [res (mr/optimize problem
                             {:strategy     :vns
                              :neighborhood n/two-opt-circular
                              :shaking      [n/swap n/insert]
                              :local-search {:strategy :steepest-descent}
                              :stop         {:max-runtime 0.3
                                             :target-score (+ optimal 1e-6)}})]
        (is (= :done (:status res)))
        (is (<= (:score res) (+ optimal 1e-6)))))

    (testing ":piped chaining parallel-tempering into steepest-descent"
      (let [res (mr/optimize problem
                             {:strategy     :piped
                              :neighborhood n/two-opt-circular
                              :stages       [{:strategy :parallel-tempering
                                              :replicas 4
                                              :stop     {:max-runtime [200 :ms]}}
                                             {:strategy :steepest-descent}]})]
        (is (= :done (:status res)))
        (is (<= (:score res) (+ optimal 1e-6)))))

    (testing ":random-search"
      (let [res (mr/optimize problem
                             {:strategy :random-search
                              :stop     {:max-steps 200}})]
        (is (= :done (:status res)))
        (is (= 10 (count (:solution res))))))

    (testing ":exhaustive finds proven global optimum"
      (let [tiny-prob {:goal  :maximize
                       :init  (fn [] 0)
                       :score (fn [x] (- (* 10 x) (* x x)))}
            res (mr/optimize tiny-prob
                             {:strategy      :exhaustive
                              :solutions-seq (range 0 11)})]
        (is (= :done (:status res)))
        (is (= 5 (:solution res)))
        (is (= 25 (:score res)))))))

(deftest tabu-all-five-formats-test
  (let [target-vec [1 2 0 1 2 0]
        prob {:goal  :minimize
              :init  (fn [] [0 0 0 0 0 0])
              :score (fn [v] (count (filter identity (map not= v target-vec))))}
        nb (n/single-assign [0 1 2])]

    (testing "1. Default FullTabuMemory (fixed and randomized [min max] tenure)"
      (let [r1 (mr/optimize prob {:strategy :tabu :neighborhood nb :tabu-size 10
                                  :stop {:max-steps 200 :target-score 0}})
            r2 (mr/optimize prob {:strategy :tabu :neighborhood nb :tabu-size [5 10]
                                  :stop {:max-steps 200 :target-score 0}})]
        (is (= 0 (:score r1)))
        (is (= 0 (:score r2)))))

    (testing "2. 1-arity move-only fn NEVER calls :apply-move during tabu check"
      (let [apply-calls (atom 0)
            tracked-nb {:all-moves  (fn [v] (for [i (range (count v))
                                                  val [0 1 2]
                                                  :when (not= val (v i))]
                                              [i val]))
                        :apply-move (fn [[i val] v]
                                      (swap! apply-calls inc)
                                      (assoc v i val))}
            res (mr/optimize (assoc prob
                                    :score-delta (fn [[i val] v cur]
                                                   (+ cur
                                                      (if (= val (target-vec i)) -1 0)
                                                      (if (= (v i) (target-vec i)) 1 0))))
                             {:strategy     :tabu
                              :neighborhood tracked-nb
                              :tabu-size    4
                              :tabu         (fn [[i _val]] [i])
                              :stop         {:max-steps 20 :target-score 0}})]
        (is (= 0 (:score res)))
        ;; With score-delta and 1-arity :tabu, apply should only be called on ACCEPTED moves (<= 20),
        ;; NOT on every candidate move (12 per step = up to 240)!
        (is (<= @apply-calls (:steps res)))))

    (testing "3. 2-arity unified fn (prev-sol on record, next-sol on check)"
      (let [res (mr/optimize prob
                             {:strategy     :tabu
                              :neighborhood nb
                              :tabu-size    5
                              :tabu         (fn [{:keys [k]} sol] [[k (sol k)]])
                              :stop         {:max-steps 200 :target-score 0}})]
        (is (= 0 (:score res)))))

    (testing "4. {:record :check} fast directed form does NOT call :apply-move during check"
      (let [apply-calls (atom 0)
            tracked-nb {:all-moves  (fn [v] (for [i (range (count v))
                                                  val [0 1 2]
                                                  :when (not= val (v i))]
                                              [i val]))
                        :apply-move (fn [[i val] v]
                                      (swap! apply-calls inc)
                                      (assoc v i val))}
            res (mr/optimize (assoc prob
                                    :score-delta (fn [[i val] v cur]
                                                   (+ cur
                                                      (if (= val (target-vec i)) -1 0)
                                                      (if (= (v i) (target-vec i)) 1 0))))
                             {:strategy     :tabu
                              :neighborhood tracked-nb
                              :tabu-size    [3 6]
                              :tabu         {:record (fn [[i _] prev-sol] [[i (prev-sol i)]])
                                             :check  (fn [[i val] _cur-sol] [[i val]])}
                              :stop         {:max-steps 20 :target-score 0}})]
        (is (= 0 (:score res)))
        (is (<= @apply-calls (:steps res)))))

    (testing "5. Custom pure functional state machine {:init :tabu? :register} + :first-improvement?"
      (let [res (mr/optimize prob
                             {:strategy           :tabu
                              :first-improvement? true
                              :neighborhood       nb
                              :tabu               {:init     {:step 0 :expires {}}
                                                   :tabu?    (fn [{:keys [step expires]} {:keys [k val]} _cur]
                                                               (> (get expires [k val] 0) step))
                                                   :register (fn [{:keys [step expires]} {:keys [k]} prev _new]
                                                               (let [s' (inc step)]
                                                                 {:step    s'
                                                                  :expires (assoc expires [k (prev k)] (+ s' 5))}))}
                              :stop               {:max-steps 200 :target-score 0}})]
        (is (= 0 (:score res)))))))

(deftest stateful-rich-evaluation-test
  ;; Maximize sum of selected numbers while carrying auxiliary :sum state inside eval map
  (let [items (vec (range 1 11))
        prob {:goal        :maximize
              :init        (fn [] #{1 2 3})
              :score       (fn [s]
                             (let [total (reduce + 0 s)]
                               {:value total :sum total :size (count s)}))
              :score-delta (fn [{:keys [add remove]} _s {:keys [sum size]}]
                             (let [sum' (+ (- sum remove) add)]
                               {:value sum' :sum sum' :size size}))}
        res (mr/optimize prob
                         {:strategy     :steepest-descent
                          :neighborhood (n/subset-swap items)})]
    (is (= #{8 9 10} (:solution res)))
    (is (= 27 (:score res)))
    (is (= {:value 27 :sum 27 :size 3} (:evaluation res)))))

(deftest hard-and-soft-constraints-test
  ;; Knapsack: maximize value, hard weight limit <= 10, soft preference against item 4
  (let [weights [4 3 5 2 6]
        values  [10 8 11 5 20]
        prob {:goal  :maximize
              :init  (fn [] #{})
              :score (fn [s] (reduce + 0 (map values s)))
              :hard-constraints
              [{:name  :weight-limit
                :check (fn [s] (<= (reduce + 0 (map weights s)) 10))}]
              :soft-constraints
              [{:name    :avoid-heavy-item-4
                :penalty (fn [s] (if (contains? s 4) 100 0))}]}
        res-sd (mr/optimize prob
                            {:strategy     :steepest-descent
                             :neighborhood (n/subset-perturbation (range 5))})
        res-pt (mr/optimize prob
                            {:strategy     :parallel-tempering
                             :replicas     4
                             :neighborhood (n/subset-perturbation (range 5))
                             :stop         {:max-runtime  [1 :second]
                                            :target-score 24}})]
    ;; Steepest descent reaches valid local optimum (>= 21) avoiding item 4
    (is (<= (reduce + 0 (map weights (:solution res-sd))) 10))
    (is (not (contains? (:solution res-sd) 4)))
    (is (= {:avoid-heavy-item-4 0} (:penalties res-sd)))
    (is (>= (:score res-sd) 21))
    (is (integer? (:score res-sd)))
    ;; Parallel Tempering escapes to global optimum #{1 2 3} (w=10, v=24)
    (is (= #{1 2 3} (:solution res-pt)))
    (is (= 24 (:score res-pt)))
    (is (= {:avoid-heavy-item-4 0} (:penalties res-pt)))
    (is (integer? (:score res-pt))))

  (testing "Unsatisfiable hard constraint returns nil :solution"
    (let [prob {:goal  :minimize
                :init  (fn [] [0 0])
                :score (fn [_] 1)
                :hard-constraints [{:name :impossible :check (fn [_] false)}]}
          res (mr/optimize prob
                           {:neighborhood (n/single-assign [0 1])
                            :stop         {:max-steps 20}})]
      (is (nil? (:solution res)))
      (is (nil? (:score res))))))

(deftest async-repl-workflow-test
  (let [{:keys [problem]} (make-circle-tsp 12)
        watched (atom 0)
        on-best-count (atom 0)
        stopped-called (atom false)]
    (testing "optimize-async without :stop, deref, add-watch, and stop!"
      (let [run (mr/optimize-async problem
                                   {:strategy     :parallel-tempering
                                    :neighborhood n/two-opt-circular
                                    :replicas     4
                                    :on-best      (fn [_] (swap! on-best-count inc))
                                    :on-stop      (fn [_] (reset! stopped-called true))})]
        (add-watch run :counter (fn [_ _ _ _] (swap! watched inc)))
        (Thread/sleep 120)
        (let [snap @run]
          (is (= :running (:status snap)))
          (is (some? (:solution snap)))
          (is (pos? (:runtime-ms snap)))
          (is (vector? (:history snap))))
        (let [final (mr/stop! run)]
          (is (= :stopped (:status final)))
          (is (some? (:solution final)))
          (is (pos? @watched))
          (is (pos? @on-best-count))
          (is @stopped-called))))

    (testing "with-open closes cleanly and await returns final state"
      (let [final (with-open [run (mr/optimize-async partition-problem
                                                     {:strategy     :parallel-tempering
                                                      :replicas     4
                                                      :neighborhood (n/combine [(n/single-assign [0 1 2]) n/pair-swap])
                                                      :stop         {:max-runtime  2
                                                                     :target-score 0}})]
                    (mr/await run))]
        (is (= :done (:status final)))
        (is (= 0 (:score final)))))))

(deftest compare-strategies-test
  (let [{:keys [problem]} (make-circle-tsp 8)
        cmp (mr/compare-strategies problem
                                   {:neighborhood n/two-opt-circular
                                    :strategies   {:rd  {:strategy :random-descent}
                                                   :pt  {:strategy :parallel-tempering :replicas 2}
                                                   :vnd {:strategy      :vnd
                                                         :neighborhoods [n/swap n/two-opt-circular]}}
                                    :stop         {:max-runtime [150 :ms]}
                                    :runs         2})]
    (is (= #{:rd :pt :vnd} (set (keys cmp))))
    (doseq [[_ summary] cmp]
      (is (= 2 (count (:runs summary))))
      (is (number? (:best-score summary)))
      (is (number? (:mean-score summary)))
      (is (= 8 (count (:best-solution summary)))))))

(deftest validation-errors-test
  (testing "blocking optimize rejects missing :stop on non-terminating strategies"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"requires :stop"
                          (mr/optimize partition-problem
                                       {:strategy     :random-descent
                                        :neighborhood (n/single-assign [0 1 2])})))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"requires :stop"
                          (mr/optimize partition-problem
                                       {:strategy     :parallel-tempering
                                        :neighborhood (n/single-assign [0 1 2])}))))

  (testing "strategy requiring :all-moves rejects random-only neighborhood"
    (let [rand-only {:random-move (fn [v] [0 1])
                     :apply-move  (fn [[i j] v] (assoc v i (v j) j (v i)))}]
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #":all-moves"
                            (mr/optimize partition-problem
                                         {:strategy     :steepest-descent
                                          :neighborhood rand-only})))))

  (testing "unknown strategy throws clear error"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Unknown :strategy"
                          (mr/optimize partition-problem
                                       {:strategy     :genetic-algorithm
                                        :neighborhood (n/single-assign [0 1 2])
                                        :stop         {:max-steps 10}})))))
