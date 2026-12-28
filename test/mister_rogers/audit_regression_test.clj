(ns mister-rogers.audit-regression-test
  "Deterministic regression tests for findings from Audit.md."
  (:require [clojure.test :refer [deftest is testing]]
            [mister-rogers.core :as mr]
            [mister-rogers.neighborhood :as n]
            [mister-rogers.protocols :as p]
            [mister-rogers.random :as r]))

(def prob {:goal :maximize :init 0 :score identity})
(def up {:random-move (constantly 1) :all-moves (constantly [1]) :apply-move +})

(deftest duplicate-soft-constraint-names-rejected-test
  ;; Finding #2
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Duplicate soft constraint"
                        (mr/optimize (assoc prob :soft-constraints
                                            [{:name :x :penalty (constantly 5)}
                                             {:name :x :penalty (constantly 2)}])
                                     {:strategy :exhaustive :solutions-seq [0 1]})))
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Duplicate soft constraint"
                        (mr/optimize (assoc prob :soft-constraints
                                            [{:name :soft-1 :penalty (constantly 1)}
                                             {:penalty (constantly 2)}])
                                     {:strategy :exhaustive :solutions-seq [0]}))))

(deftest on-stop-status-and-step-numbering-test
  ;; Findings #4, #5, #34
  (let [start-snap (atom nil)
        stop-snap (atom nil)
        res (mr/optimize prob {:neighborhood up
                               :stop         {:max-steps 2}
                               :on-start     #(reset! start-snap %)
                               :on-stop      #(reset! stop-snap %)})]
    (is (= :done (:status @stop-snap)))
    (is (= 0 (:accepted-moves @start-snap)))
    (is (= 0 (:rejected-moves @start-snap)))
    (is (= [0 1 2] (mapv :step (:history res))))
    (is (= [0 1 2] (mapv :solution (:history res))))))

(deftest random-geometric-and-weighted-stability-test
  ;; Findings #6, #41
  (dotimes [_ 20]
    (let [g (r/geometric 1e-18)]
      (is (pos? g))))
  (dotimes [_ 50]
    (let [x (r/weighted (array-map :a Double/MAX_VALUE :b Double/MAX_VALUE :none 0))]
      (is (#{:a :b} x)))))

(deftest combined-custom-move-cache-isolation-test
  ;; Finding #8
  (let [to (fn [x]
             {:all-moves  (constantly [[:m]])
              :move-type  (keyword (str "to" x))
              :apply-move (fn [_ _] x)})]
    (doseq [strat [:steepest-descent :tabu]]
      (let [res (mr/optimize prob {:strategy     strat
                                   :neighborhood (n/combine [(to 1) (to 2)])
                                   :stop         {:max-steps 1}})]
        (is (= 2 (:solution res)) (str "strategy " strat " should pick 2, not cached 1"))))
    (let [res (mr/optimize (assoc prob :hard-constraints [{:check #(>= % 0)}])
                           {:strategy     :steepest-descent
                            :neighborhood (n/combine [(to -1) (to 2)])
                            :stop         {:max-steps 1}})]
      (is (= 2 (:solution res))))))

(deftest subset-swap-false-and-nil-elements-test
  ;; Finding #9
  (doseq [elem [false nil]]
    (let [nb (n/subset-swap [elem :a :b])
          sol #{elem :a}
          moves (vec (p/all-moves nb sol))]
      (is (= 2 (p/num-moves nb sol) (count moves)))
      (doseq [m moves]
        (let [s' (n/apply-move m sol)]
          (is (= 2 (count s')))
          (is (not= sol s')))))))

(deftest tabu-fixed-vs-randomized-tenure-consistency-test
  ;; Finding #10
  (let [flip-nb {:all-neighbors (fn [x] [(- 1 x)])}
        r-fixed (mr/optimize prob {:strategy :tabu :neighborhood flip-nb
                                   :tabu-size 1 :stop {:max-steps 5}})
        r-rand  (mr/optimize prob {:strategy :tabu :neighborhood flip-nb
                                   :tabu-size [1 1] :stop {:max-steps 5}})]
    ;; Both accept move 0 -> 1 and then block 1 -> 0 on the next step
    (is (= (:accepted-moves r-fixed) (:accepted-moves r-rand) 1))))

(deftest neighborhood-edge-cases-test
  ;; Findings #11, #12, #13, #14
  (testing "#11 combine-uniform validates upfront"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"combine-uniform"
                          (n/combine-uniform [{:random-neighbor inc}]))))

  (testing "#11 single-assign with out-of-domain value is uniform across moves"
    ;; [1 nil] with domain [1 2]: index 0 has 1 move (1->2), index 1 has 2 moves (nil->1, nil->2)
    (let [nb (n/single-assign [1 2])
          counts (frequencies (repeatedly 6000 #(:k (p/random-move nb [1 nil]))))]
      (is (< 1600 (counts 0 0) 2400))
      (is (< 3600 (counts 1 0) 4400))))

  (testing "#12 combine resamples proportionally when first child returns nil"
    (let [empty-nb {:random-move (constantly nil) :apply-move (fn [_ s] s)}
          nb-a     {:random-move (constantly :a)  :apply-move (fn [_ _] :a)}
          nb-b     {:random-move (constantly :b)  :apply-move (fn [_ _] :b)}
          c (n/combine [empty-nb nb-a nb-b])
          counts (frequencies (repeatedly 4000 #(p/unwrap-move (p/random-move c 0))))]
      (is (< 1700 (counts :a 0) 2300))
      (is (< 1700 (counts :b 0) 2300))))

  (testing "#13 random-neighbor returning false is not dropped"
    (let [res (mr/optimize {:goal :maximize :init true :score #(if % 0 1)}
                           {:neighborhood {:random-neighbor (constantly false)}
                            :stop         {:max-steps 1}})]
      (is (false? (:solution res)))
      (is (= 1 (:score res)))))

  (testing "#14 subvec works in TwoOpt, TwoOptCircular, Insert"
    (let [sv (subvec [0 1 2 3] 1)] ;; [1 2 3]
      (is (= [2 1 3] (n/apply-move (n/->TwoOpt 0 1) sv)))
      (is (= [3 2 1] (n/apply-move (n/->TwoOptCircular 2 0) sv)))
      (is (= [2 1 3] (n/apply-move (n/->Insert 0 1) sv))))))

(deftest stop-validation-and-nested-bounds-test
  ;; Findings #16, #17, #38, #44
  (testing "#16 unbounded child in :piped or :vns with outer :max-steps rejected"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"requires :stop"
                          (mr/optimize prob {:strategy :piped :neighborhood up
                                             :stages [{:strategy :random-descent}]
                                             :stop {:max-steps 2}})))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"requires :stop"
                          (mr/optimize prob {:strategy :vns :neighborhood up :shaking [up]
                                             :local-search {:strategy :random-descent}
                                             :stop {:max-steps 2}}))))

  (testing "#17 nil/false stop values and fractional step limits rejected"
    (is (thrown? clojure.lang.ExceptionInfo
                 (mr/optimize prob {:neighborhood up :stop {:max-steps nil}})))
    (is (thrown? clojure.lang.ExceptionInfo
                 (mr/optimize prob {:neighborhood up :stop {:target-score nil}})))
    (is (thrown? clojure.lang.ExceptionInfo
                 (mr/optimize prob {:neighborhood up :stop {:max-runtime false}})))
    (is (thrown? clojure.lang.ExceptionInfo
                 (mr/optimize prob {:neighborhood up :stop {:max-steps 1.9}}))))

  (testing "#38 invalid :runs rejected in compare-strategies"
    (is (thrown? clojure.lang.ExceptionInfo
                 (mr/compare-strategies prob {:neighborhood up :strategies {:a {}}
                                              :stop {:max-steps 1} :runs 0})))
    (is (thrown? clojure.lang.ExceptionInfo
                 (mr/compare-strategies prob {:neighborhood up :strategies {:a {}}
                                              :stop {:max-steps 1} :runs 1.5}))))

  (testing "#44 invalid :cooling rejected"
    (doseq [bad [-1 0 1.0 1.5 ##NaN]]
      (is (thrown? clojure.lang.ExceptionInfo
                   (mr/optimize prob {:strategy :simulated-annealing
                                      :neighborhood up
                                      :min-temp 0.1 :max-temp 1.0
                                      :cooling bad
                                      :stop {:max-steps 5}}))))))

(deftest exception-cleanup-watch-and-self-stop-test
  ;; Findings #18, #19, #20, #30, #47
  (testing "#18 async exception reports :status :error and disposes cleanly"
    (let [run (mr/optimize-async prob {:strategy :random-search
                                       :stop {:max-steps 5}
                                       :on-step (fn [_] (throw (ex-info "boom" {})))})
          res (mr/await run 2000 :timeout)]
      (is (not= :timeout res))
      (is (= :error (:status res)))
      (is (= "boom" (.getMessage ^Throwable (:error res)))))

    (let [run (mr/optimize-async prob {:strategy :parallel-tempering
                                       :replicas 2 :min-temp 1 :max-temp 2
                                       :neighborhood {:random-neighbor (fn [_] (throw (ex-info "pt-boom" {})))}
                                       :stop {:max-steps 5}})
          res (mr/await run 2000 :timeout)]
      (is (not= :timeout res))
      (is (= :error (:status res)))
      (is (some? (:error res)))))

  (testing "#18 sync optimize rethrows user exception"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"sync-boom"
                          (mr/optimize prob {:neighborhood up
                                             :stop {:max-steps 5}
                                             :on-step (fn [_] (throw (ex-info "sync-boom" {})))}))))

  (testing "#19 throwing watch does not strand await"
    (let [gate (promise)
          run (mr/optimize-async prob {:neighborhood up
                                       :stop {:max-steps 3}
                                       :on-start (fn [_] @gate)})]
      (add-watch run :bad (fn [_ _ _ new-v]
                            (when (= :done (:status new-v))
                              (throw (ex-info "watch-boom" {})))))
      (deliver gate true)
      (let [res (mr/await run 2000 :timeout)]
        (is (not= :timeout res))
        (is (= :done (:status res))))))

  (testing "#20 calling stop! from inside :on-step does not deadlock"
    (let [handle (promise)
          run (mr/optimize-async prob {:neighborhood up
                                       :stop {:max-steps 10}
                                       :on-step (fn [_] (mr/stop! @handle))})]
      (deliver handle run)
      (let [res (mr/await run 2000 :timeout)]
        (is (not= :timeout res))
        (is (= :stopped (:status res))))))

  (testing "#30 optimize-async returns without calibrating on caller thread"
    (let [caller (Thread/currentThread)
          called-on-caller? (atom false)
          p-track {:goal :minimize
                   :init (fn []
                           (when (identical? caller (Thread/currentThread))
                             (reset! called-on-caller? true))
                           10)
                   :score identity}
          run (mr/optimize-async p-track {:strategy :metropolis
                                          :neighborhood {:random-neighbor dec}
                                          :stop {:max-steps 5}})
          res (mr/await run 2000 :timeout)]
      (is (not= :timeout res))
      (is (false? @called-on-caller?))))

  (testing "#47 watch sees consistent :steps and single terminal notification"
    (let [gate (promise)
          events (atom [])
          run (mr/optimize-async prob {:neighborhood up
                                       :stop {:max-steps 3}
                                       :on-start (fn [_] @gate)})]
      (add-watch run :rec (fn [_ _ _ v] (swap! events conj (select-keys v [:status :score :steps]))))
      (deliver gate true)
      (let [res (mr/await run 2000 :timeout)]
        (is (= :done (:status res)))
        (is (= 1 (count (filter #(= :done (:status %)) @events))))))))

(deftest vns-and-piped-and-exhaustive-fixes-test
  ;; Findings #22, #31, #32, #33, #35, #36, #37, #39, #40
  (testing "#22 VNS accepts feasible solution over invalid start"
    (let [z {:random-neighbor (constantly 0) :all-neighbors (constantly [0])}
          res (mr/optimize (assoc prob :init 10 :hard-constraints [{:check zero?}])
                           {:strategy :vns :shaking [z] :neighborhood z
                            :local-search {:strategy :steepest-descent}
                            :stop {:max-steps 2}})]
      (is (= 0 (:solution res)))
      (is (= 0 (:score res)))))

  (testing "#35 Parallel Tempering inside VNS starts from shaken solution"
    (let [seen (atom [])
          res (mr/optimize
               prob
               {:strategy     :vns
                :shaking      [{:random-neighbor (constantly 10)}]
                :local-search {:strategy      :parallel-tempering
                               :replicas      2
                               :min-temp      1
                               :max-temp      2
                               :replica-steps 1
                               :neighborhood  {:random-neighbor
                                               (fn [x] (swap! seen conj x) (inc x))}
                               :stop          {:max-steps 1}}
                :stop         {:max-steps 1}})]
      (is (every? #(>= % 10) @seen))
      (is (>= (:solution res) 11))))

  (testing "#39 nested :piped flattens and runs cleanly"
    (let [res (mr/optimize prob {:strategy     :piped
                                 :neighborhood up
                                 :stages       [{:strategy :piped
                                                 :stages   [{:strategy :random-descent
                                                             :stop     {:max-steps 3}}]}]})]
      (is (= :done (:status res)))
      (is (= 3 (:solution res)))))

  (testing "#36 :piped stage stops immediately when incoming solution already meets :target-score"
    (let [calls (atom 0)
          res (mr/optimize prob {:strategy :piped
                                 :stages   [{:strategy     :random-descent
                                             :neighborhood up
                                             :stop         {:max-steps 10}}
                                            {:strategy     :random-descent
                                             :neighborhood {:random-neighbor (fn [x] (swap! calls inc) (inc x))}
                                             :stop         {:target-score 10 :max-steps 5}}]})]
      (is (= 10 (:solution res)))
      (is (= 0 @calls))))

  (testing "#40 VNS calibrates temperature once (not per shake) and exposes :calibrated-temps"
    (let [init-calls (atom 0)
          p-cnt {:goal :maximize
                 :init (fn [] (swap! init-calls inc) 0)
                 :score identity}
          res (mr/optimize p-cnt {:strategy     :vns
                                  :shaking      [up]
                                  :local-search {:strategy     :simulated-annealing
                                                 :neighborhood {:random-neighbor dec}
                                                 :stop         {:max-steps 1}}
                                  :stop         {:max-steps 10}})]
      (is (some? (:calibrated-temps res)))
      ;; 5 calibration starts + 1 VNS start = 6 (NOT 51!)
      (is (<= @init-calls 10))))

  (testing "#31 explicit single temp bound preserved; reversed bounds rejected"
    (let [r-sa (mr/optimize prob {:strategy :simulated-annealing
                                  :neighborhood {:random-neighbor dec}
                                  :min-temp 50
                                  :stop {:max-steps 2}})
          r-pt (mr/optimize prob {:strategy :parallel-tempering
                                  :replicas 2
                                  :neighborhood {:random-neighbor dec}
                                  :min-temp 50
                                  :stop {:max-steps 1}})]
      (is (= 50.0 (get-in r-sa [:calibrated-temps :min-temp])))
      (is (> (get-in r-sa [:calibrated-temps :max-temp]) 50.0))
      (is (= 50.0 (get-in r-pt [:calibrated-temps :min-temp])))
      (is (> (get-in r-pt [:calibrated-temps :max-temp]) 50.0)))
    (is (thrown? clojure.lang.ExceptionInfo
                 (mr/optimize prob {:strategy :simulated-annealing
                                    :neighborhood up
                                    :min-temp 5 :max-temp 1
                                    :stop {:max-steps 1}}))))

  (testing "#32 nonfinite score or penalty throws"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"finite"
                          (mr/optimize (assoc prob :score (constantly ##NaN))
                                       {:strategy :exhaustive :solutions-seq [0]})))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"finite"
                          (mr/optimize (assoc prob :soft-constraints [{:name :bad :penalty (constantly ##NaN)}])
                                       {:strategy :exhaustive :solutions-seq [0]}))))

  (testing "#33 Long/MAX_VALUE score + soft penalty uses promoting arithmetic without overflow"
    (let [res (mr/optimize {:goal :minimize :init 0 :score (constantly Long/MAX_VALUE)
                            :soft-constraints [{:name :p :penalty (constantly 1)}]}
                           {:strategy :exhaustive :solutions-seq [0]})]
      (is (= (+' Long/MAX_VALUE 1) (:score res)))))

  (testing "#37 exhaustive does not force 2nd lazy element when 1st hits limit"
    (let [res (mr/optimize prob
                           {:strategy      :exhaustive
                            :solutions-seq (lazy-seq (cons 1 (lazy-seq (throw (ex-info "should-not-realize" {})))))
                            :stop          {:max-steps 1 :target-score 1}})]
      (is (= 1 (:solution res))))))

;; ---------------------------------------------------------------------------
;; Follow-up audit regression tests (#49 - #75)
;; ---------------------------------------------------------------------------

(def ^:dynamic *test-limit* 1000)
(def ^:dynamic *test-factor* 1)

(defrecord ReuseLabel []
  p/IMove
  (apply-move [this _] (case (n/move-type this) :a 1 :b 2)))

(deftest followup-49-to-55-concurrency-and-combine-test
  (testing "#49 Parallel Tempering callback on replica thread calling stop! does not deadlock"
    (let [handle (promise)
          run (mr/optimize-async
               prob {:strategy :parallel-tempering :neighborhood up
                     :replicas 2 :replica-steps 3 :min-temp 1 :max-temp 2
                     :stop {:max-steps 2}
                     :on-best (fn [{:keys [score]}]
                                (when (= score 1) (mr/stop! @handle)))})]
      (deliver handle run)
      (let [res (mr/await run 2000 :timeout)]
        (is (not= :timeout res))
        (is (#{:stopped :done} (:status res))))))

  (testing "#50 combining >64 neighborhoods does not alias index 64 with index 0"
    (let [empty-nb {:random-neighbor (constantly nil)}
          nb (n/combine (conj (vec (repeat 64 empty-nb)) {:random-neighbor inc}))]
      (is (every? #(= 1 (:sol %)) (repeatedly 200 #(p/random-move nb 0))))))

  (testing "#51 combining with extreme weight ratio 1e18:1 resamples non-empty child"
    (let [nb (n/combine (array-map {:random-neighbor (constantly nil)} 1e18
                                   {:random-neighbor inc} 1))]
      (is (every? #(= 1 (:sol %)) (repeatedly 100 #(p/random-move nb 0))))))

  (testing "#52 target hit at initialization records step 0 and runtime-ms 0"
    (let [res (mr/optimize prob {:neighborhood up :stop {:target-score 0 :max-steps 2}})
          h (first (:history res))]
      (is (= 0 (:steps res)))
      (is (= 0 (:step h)))
      (is (= 0 (:runtime-ms h)))
      (is (= 0 (:delta-ms h)))))

  (testing "#53 nested :piped with group-level :stop or callbacks is rejected upfront"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Nested :piped"
                          (mr/optimize prob {:strategy :piped :neighborhood up
                                             :stages [{:strategy :piped :stop {:target-score 0}
                                                       :stages [{:stop {:max-steps 3}}]}]}))))

  (testing "#54 calibration failure does not start endless search"
    (let [run (mr/optimize-async
               prob {:strategy :parallel-tempering :replicas 2 :replica-steps 2
                     :neighborhood {:random-neighbor
                                    (fn [_] (throw (ex-info "calibration failed" {})))}})
          res (mr/await run 2000 :timeout)]
      (is (not= :timeout res))
      (is (= :error (:status res)))
      (is (= 0 (:steps res)))
      (is (= "calibration failed" (.getMessage ^Throwable (:error res))))))

  (testing "#55 throwing apply-move and throwing improvement watch cleanly dispose JAMES"
    (let [run (mr/optimize-async
               prob {:strategy :parallel-tempering :replicas 2 :replica-steps 3
                     :min-temp 1 :max-temp 2 :stop {:max-steps 2}
                     :neighborhood (assoc up :apply-move
                                          (fn [_ _] (throw (ex-info "apply failed" {}))))})
          res (mr/await run 2000 :timeout)]
      (is (not= :timeout res))
      (is (= :error (:status res)))
      (is (= "DISPOSED" (str (.getStatus @(.-v-search run))))))

    (let [gate (promise)
          run (mr/optimize-async prob {:neighborhood up :stop {:max-steps 3}
                                       :on-start (fn [_] @gate)})]
      (add-watch run :boom-on-imp (fn [_ _ _ v]
                                    (when (= 1 (:score v))
                                      (throw (ex-info "watch-imp-boom" {})))))
      (deliver gate true)
      (let [res (mr/await run 2000 :timeout)]
        (is (not= :timeout res))
        (is (= :error (:status res)))
        (is (= "DISPOSED" (str (.getStatus @(.-v-search run)))))))))

(deftest followup-56-to-67-vns-tabu-numeric-and-bindings-test
  (testing "#56 VNS rejects invalid shakes before scoring or launching child"
    (let [res (mr/optimize (assoc prob :hard-constraints [{:check zero?}]
                                  :score (fn [x] (if (zero? x) x (throw (ex-info "scored invalid" {:x x})))))
                           {:strategy :vns :shaking [up] :neighborhood up :stop {:max-steps 2}})]
      (is (= 0 (:solution res)))))

  (testing "#57 default tabu aspiration handles absent best evaluation (infeasible start)"
    (let [res (mr/optimize (assoc prob :hard-constraints [{:check pos?}])
                           {:strategy :tabu :neighborhood up :stop {:max-steps 1}
                            :tabu {:init 0 :tabu? (constantly true)
                                   :register (fn [mem _ _ _] mem)}})]
      (is (= 1 (:solution res)))))

  (testing "#58 ambiguous variadic :tabu fn rejected with clear error"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Ambiguous :tabu"
                          (mr/optimize prob {:strategy :tabu :neighborhood up
                                             :tabu (comp vector identity)
                                             :stop {:max-steps 2}}))))

  (testing "#59 combined finite base + finite penalty overflowing to Inf throws"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"overflowed"
                          (mr/optimize {:goal :minimize :init 0
                                        :score (fn [x] (if (zero? x) 1.7e308 1.6e308))
                                        :soft-constraints [{:penalty (constantly 1e308)}]}
                                       {:strategy :exhaustive :solutions-seq [0 1]}))))

  (testing "#60 mixed BigDecimal and Ratio scores combine cleanly without exception"
    (let [res (mr/optimize {:goal :minimize :init 0
                            :score (constantly 1M)
                            :soft-constraints [{:name :r :penalty (constantly 1/3)}]}
                           {:strategy :exhaustive :solutions-seq [0]})]
      (is (= 4/3 (:score res)))))

  (testing "#61 compare-strategies mean does not overflow on Double/MAX_VALUE"
    (let [cmp (mr/compare-strategies (assoc prob :score (constantly Double/MAX_VALUE))
                                     {:runs 2 :strategies {:a {:strategy :exhaustive :solutions-seq [0]}}})]
      (is (Double/isFinite (double (get-in cmp [:a :mean-score]))))))

  (testing "#62 auto-calibration geometric mean does not overflow to Inf on 1e200"
    (let [res (mr/optimize prob {:strategy :metropolis
                                 :neighborhood {:random-neighbor #(- % 1e200)}
                                 :stop {:max-steps 3}})]
      (is (Double/isFinite (double (get-in res [:calibrated-temps :temp]))))))

  (testing "#63 dynamic bindings propagate across Parallel Tempering replica threads and async workers"
    (let [bound-prob (assoc prob
                            :score (fn [x] (* *test-factor* x))
                            :hard-constraints [{:check (fn [x] (<= x *test-limit*))}])]
      (binding [*test-limit* 0 *test-factor* -1]
        (let [res (mr/optimize bound-prob
                               {:strategy :parallel-tempering :neighborhood up
                                :replicas 2 :replica-steps 3 :min-temp 1 :max-temp 2
                                :stop {:max-steps 2}})]
          (is (= 0 (:solution res)))
          (is (= 0 (:score res))))
        (let [run (mr/optimize-async bound-prob {:neighborhood up :stop {:max-steps 2}})
              res (mr/await run 2000 :timeout)]
          (is (= 0 (:solution res)))))))

  (testing "#64 finite worsening move with huge delta does not disappear in tabu"
    (let [nb {:all-neighbors (fn [x] (cond (= x 1.0e308) [-1.0e308]
                                           (neg? x) [1.5e308]
                                           :else []))}
          r-def (mr/optimize (assoc prob :init 1.0e308)
                             {:strategy :tabu :neighborhood nb :stop {:max-steps 3}})
          r-fi  (mr/optimize (assoc prob :init 1.0e308)
                             {:strategy :tabu :first-improvement? true
                              :neighborhood nb :stop {:max-steps 3}})]
      (is (= 1.5e308 (:solution r-def)))
      (is (= 1.5e308 (:solution r-fi)))))

  (testing "#65 pipeline stage observers fire when pipeline is a VNS child"
    (let [seen (atom [])
          stage {:strategy :random-descent :neighborhood up :stop {:max-steps 2}
                 :on-best #(swap! seen conj (:score %))}
          res (mr/optimize prob {:strategy :vns :shaking [up]
                                 :local-search {:strategy :piped :stages [stage]}
                                 :stop {:max-steps 1}})]
      (is (= 3 (:score res)))
      (is (seq @seen))))

  (testing "#66 best-move searches rank exact integers directly without subtraction cancellation"
    (let [nb {:all-neighbors (fn [x] (if (neg? x) [3 4] []))}
          p-big (assoc prob :init -9007199254740992)]
      (is (= 4 (:solution (mr/optimize p-big {:strategy :steepest-descent :neighborhood nb}))))
      (is (= 4 (:solution (mr/optimize p-big {:strategy :vnd :neighborhoods [nb]}))))
      (is (= 4 (:solution (mr/optimize p-big {:strategy :tabu :neighborhood nb :stop {:max-steps 1}}))))))

  (testing "#67 default tabu validates before evaluating for aspiration"
    (let [res (mr/optimize (assoc prob :hard-constraints [{:check zero?}]
                                  :score (fn [x] (if (zero? x) x (throw (ex-info "invalid" {:x x})))))
                           {:strategy :tabu :neighborhood up :stop {:max-steps 1}
                            :tabu {:tabu? (constantly true) :register (fn [s _ _ _] s)}})]
      (is (= 0 (:solution res))))))

(deftest followup-68-to-75-subsets-watches-and-cache-test
  (testing "#68 mixed-domain subset-swap counts and sampling agree"
    (let [nb (n/combine [(n/subset-swap [:a :b]) (n/subset-swap [:c :d])])
          s #{:a :c}]
      (is (= 4 (p/num-moves nb s) (count (p/all-moves nb s))))
      (is (some? (p/random-move nb s))))
    (let [nb (n/subset-swap [:a :b])
          s #{:a :c :d}]
      (is (= 3 (p/num-moves nb s) (count (p/all-moves nb s))))))

  (testing "#69 watch and deref report consistent :steps"
    (let [gate (promise)
          pairs (atom [])
          run (mr/optimize-async prob {:neighborhood up :stop {:max-steps 3}
                                       :on-start (fn [_] @gate)})]
      (add-watch run :chk (fn [_ r _ new-v]
                            (when (= :running (:status new-v))
                              (swap! pairs conj [(:steps new-v) (:steps @r)]))))
      (deliver gate true)
      (mr/await run 2000 :timeout)
      (is (seq @pairs))
      (is (every? (fn [[a b]] (= a b)) @pairs))))

  (testing "#70 set-validator! on read-only SearchRun throws UnsupportedOperationException"
    (let [run (mr/optimize-async prob {:neighborhood up :stop {:max-steps 1}})]
      (is (thrown? UnsupportedOperationException (set-validator! run (constantly true))))
      (mr/await run 2000 :timeout)))

  (testing "#71 skipped pipeline stages after parent target hit do not fire callbacks"
    (let [s2-events (atom [])
          res (mr/optimize prob {:strategy :piped :stop {:target-score 2}
                                 :stages [{:strategy :random-descent :neighborhood up :stop {:max-steps 2}}
                                          {:strategy :random-descent :neighborhood up :stop {:max-steps 2}
                                           :on-start #(swap! s2-events conj :start)
                                           :on-best  #(swap! s2-events conj :best)
                                           :on-stop  #(swap! s2-events conj :stop)}]})]
      (is (= 2 (:solution res)))
      (is (empty? @s2-events))))

  (testing "#72 tagged IMove records do not collide in JAMES cache"
    (let [nb (n/combine [{:move-type :a :all-moves (constantly [(->ReuseLabel)])}
                         {:move-type :b :all-moves (constantly [(->ReuseLabel)])}])
          res (mr/optimize prob {:strategy :steepest-descent
                                 :neighborhood nb :stop {:max-steps 1}})]
      (is (= 2 (:solution res)))))

  (testing "#73 combine-uniform falls back to all-moves count for protocol INeighborhood returning nil"
    (let [nb (reify p/INeighborhood
               (random-move [_ _] (n/->Swap 0 1))
               (all-moves [_ _] [(n/->Swap 0 1)])
               (num-moves [_ _] nil))
          cu (n/combine-uniform [nb])]
      (is (= (n/->Swap 0 1) (p/random-move cu [1 2])))))

  (testing "#74 explicit nil temp in VNS local-search does not undo pre-calibration"
    (let [init-calls (atom 0)
          p-cnt {:goal :maximize :init (fn [] (swap! init-calls inc) 0) :score identity}
          res (mr/optimize p-cnt {:strategy :vns :shaking [up]
                                  :local-search {:strategy :simulated-annealing
                                                 :min-temp nil
                                                 :neighborhood {:random-neighbor dec}
                                                 :stop {:max-steps 1}}
                                  :stop {:max-steps 3}})]
      (is (some? (:calibrated-temps res)))
      ;; 5 calibration starts + 1 VNS start = 6 (NOT 21!)
      (is (<= @init-calls 10))))

  (testing "#75 throwing :on-stop publishes exactly one terminal status (:error)"
    (let [gate (promise)
          statuses (atom [])
          run (mr/optimize-async prob {:neighborhood up :stop {:max-steps 1}
                                       :on-start (fn [_] @gate)
                                       :on-stop (fn [_] (throw (ex-info "stop-boom" {})))})]
      (add-watch run :st (fn [_ _ _ v] (swap! statuses conj (:status v))))
      (deliver gate true)
      (let [res (mr/await run 2000 :timeout)]
        (is (= :error (:status res)))
        (is (= [:error] (filter #{:done :stopped :error} @statuses)))))))
