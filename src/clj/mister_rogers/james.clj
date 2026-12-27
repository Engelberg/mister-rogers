(ns mister-rogers.james
  "Internal bridge between Mister Rogers's declarative Clojure API and the
   Java JAMES (org.jamesframework) execution engine."
  (:require [mister-rogers.protocols :as p]
            [mister-rogers.neighborhood :as n])
  (:import [clojure.lang Util]
           [io.github.engelberg.mister_rogers FirstImprovementTabuSearch SimulatedAnnealing Solution]
           [java.util ArrayList Collection List Random]
           [java.util.concurrent ThreadLocalRandom TimeUnit]
           [org.jamesframework.core.factory LocalSearchFactory]
           [org.jamesframework.core.problems GenericProblem Problem]
           [org.jamesframework.core.problems.constraints Constraint PenalizingConstraint]
           [org.jamesframework.core.problems.constraints.validations
            PenalizingValidation SimpleValidation Validation]
           [org.jamesframework.core.problems.objectives Objective]
           [org.jamesframework.core.problems.objectives.evaluations
            Evaluation PenalizedEvaluation]
           [org.jamesframework.core.problems.sol RandomSolutionGenerator]
           [org.jamesframework.core.search LocalSearch NeighbourhoodSearch Search]
           [org.jamesframework.core.search.algo
            MetropolisSearch ParallelTempering PipedLocalSearch
            RandomDescent RandomSearch SteepestDescent]
           [org.jamesframework.core.search.algo.exh ExhaustiveSearch SolutionIterator]
           [org.jamesframework.core.search.algo.tabu FullTabuMemory TabuMemory TabuSearch]
           [org.jamesframework.core.search.algo.vns
            VariableNeighbourhoodDescent VariableNeighbourhoodSearch]
           [org.jamesframework.core.search.listeners SearchListener]
           [org.jamesframework.core.search.neigh Move Neighbourhood]
           [org.jamesframework.core.search.status SearchStatus]
           [org.jamesframework.core.search.stopcriteria
            MaxRuntime MaxSteps MaxStepsWithoutImprovement
            MaxTimeWithoutImprovement MinDelta StopCriterion]))

;; ---------------------------------------------------------------------------
;; Evaluation & Validation wrappers (preserving exact Clojure numeric types)
;; ---------------------------------------------------------------------------

(deftype WrapEvaluation [raw ^double dval]
  Evaluation
  (getValue [_] dval))

(defn wrap-evaluation ^WrapEvaluation [raw]
  (let [v (p/eval-value raw)]
    (WrapEvaluation. raw (double v))))

(deftype WrapPenalizingValidation [raw-penalty ^double dval]
  PenalizingValidation
  (passed [_] (<= dval 0.0))
  (getPenalty [_] (if (> dval 0.0) dval 0.0)))

(defn wrap-penalizing-validation ^WrapPenalizingValidation [raw]
  (when-not (number? raw)
    (throw (ex-info "Soft constraint :penalty must return a number" {:returned raw})))
  (let [d (double raw)]
    (if (> d 0.0)
      (WrapPenalizingValidation. raw d)
      (WrapPenalizingValidation. (if (integer? raw) 0 0.0) 0.0))))

(defn extract-score-and-penalties
  "Extracts exact Clojure {:score ... :evaluation ... :penalties ...} from a JAMES Evaluation."
  [eval minimizing? soft-entries]
  (cond
    (nil? eval)
    {:score nil :evaluation nil}

    (instance? WrapEvaluation eval)
    (let [raw (.-raw ^WrapEvaluation eval)]
      {:score (p/eval-value raw)
       :evaluation raw})

    (instance? PenalizedEvaluation eval)
    (let [^PenalizedEvaluation pe eval
          base-eval (.getEvaluation pe)
          base-raw (if (instance? WrapEvaluation base-eval)
                     (.-raw ^WrapEvaluation base-eval)
                     (.getValue base-eval))
          base-num (p/eval-value base-raw)
          penalties (reduce (fn [acc [cname cobj]]
                              (let [pv (.getPenalizingValidation pe cobj)
                                    pnum (cond
                                           (nil? pv) 0
                                           (instance? WrapPenalizingValidation pv)
                                           (.-raw-penalty ^WrapPenalizingValidation pv)
                                           :else (.getPenalty ^PenalizingValidation pv))]
                                (assoc acc cname pnum)))
                            {}
                            soft-entries)
          total-pen (reduce + 0 (vals penalties))
          score (if minimizing?
                  (+ base-num total-pen)
                  (- base-num total-pen))]
      {:score score
       :evaluation base-raw
       :penalties penalties})

    :else
    (let [v (.getValue ^Evaluation eval)]
      {:score v :evaluation v})))

;; ---------------------------------------------------------------------------
;; Move & Neighborhood wrappers
;; ---------------------------------------------------------------------------

(deftype WrapMove [move]
  Move
  (apply [_ solution]
    (let [^Solution s solution
          prev (.-o s)]
      (set! (.-undo s) prev)
      (set! (.-o s) (p/apply-move move prev))))
  (undo [_ solution]
    (let [^Solution s solution]
      (set! (.-o s) (.-undo s))))
  Object
  (equals [this other]
    (cond
      (identical? this other) true
      (instance? WrapMove other)
      (Util/equiv (p/unwrap-move move) (p/unwrap-move (.-move ^WrapMove other)))
      :else false))
  (hashCode [_]
    (Util/hasheq (p/unwrap-move move)))
  (toString [_]
    (str (p/unwrap-move move))))

(defn build-neighborhood
  "Wraps a Clojure neighborhood (built-in or custom map) as a JAMES Neighbourhood."
  [neigh]
  (let [norm (n/normalize-neighborhood neigh)]
    (reify Neighbourhood
      (getRandomMove [_ solution _rnd]
        (when-let [m (p/random-move norm (.-o ^Solution solution))]
          (WrapMove. m)))
      (getAllMoves [_ solution]
        (let [ms (p/all-moves norm (.-o ^Solution solution))
              out (ArrayList.)]
          (doseq [m ms]
            (.add out (WrapMove. m)))
          out)))))

;; ---------------------------------------------------------------------------
;; Problem wrapper
;; ---------------------------------------------------------------------------

(defn- build-objective [minimizing? score-fn score-delta-fn]
  (let [min? (boolean minimizing?)]
    (if score-delta-fn
      (reify Objective
        (isMinimizing [_] min?)
        (evaluate [_ solution _data]
          (wrap-evaluation (score-fn (.-o ^Solution solution))))
        (evaluate [_ move cur-sol cur-eval _data]
          (let [raw-move (.-move ^WrapMove move)
                user-move (p/unwrap-move raw-move)
                cur-s (.-o ^Solution cur-sol)
                cur-raw (if (instance? WrapEvaluation cur-eval)
                          (.-raw ^WrapEvaluation cur-eval)
                          (.getValue ^Evaluation cur-eval))
                delta-res (score-delta-fn user-move cur-s cur-raw)]
            (wrap-evaluation
             (if (some? delta-res)
               delta-res
               (score-fn (p/apply-move raw-move cur-s)))))))
      (reify Objective
        (isMinimizing [_] min?)
        (evaluate [_ solution _data]
          (wrap-evaluation (score-fn (.-o ^Solution solution))))))))

(defn- build-hard-constraint [{:keys [check check-delta] :as c}]
  (when-not (fn? check)
    (throw (ex-info "Hard constraint must define a :check function" {:constraint c})))
  (if check-delta
    (reify Constraint
      (validate [_ solution _data]
        (if (check (.-o ^Solution solution))
          SimpleValidation/PASSED
          SimpleValidation/FAILED))
      (validate [_ move cur-sol cur-val _data]
        (let [user-move (p/unwrap-move (.-move ^WrapMove move))]
          (if (check-delta user-move (.-o ^Solution cur-sol) (.passed ^Validation cur-val))
            SimpleValidation/PASSED
            SimpleValidation/FAILED))))
    (reify Constraint
      (validate [_ solution _data]
        (if (check (.-o ^Solution solution))
          SimpleValidation/PASSED
          SimpleValidation/FAILED)))))

(defn- build-soft-constraint [{:keys [penalty penalty-delta] :as c}]
  (when-not (fn? penalty)
    (throw (ex-info "Soft constraint must define a :penalty function" {:constraint c})))
  (if penalty-delta
    (reify PenalizingConstraint
      (validate [_ solution _data]
        (wrap-penalizing-validation (penalty (.-o ^Solution solution))))
      (validate [_ move cur-sol cur-val _data]
        (let [user-move (p/unwrap-move (.-move ^WrapMove move))
              cur-pen (if (instance? WrapPenalizingValidation cur-val)
                        (.-raw-penalty ^WrapPenalizingValidation cur-val)
                        (.getPenalty ^PenalizingValidation cur-val))]
          (wrap-penalizing-validation
           (penalty-delta user-move (.-o ^Solution cur-sol) cur-pen)))))
    (reify PenalizingConstraint
      (validate [_ solution _data]
        (wrap-penalizing-validation (penalty (.-o ^Solution solution)))))))

(defn build-problem
  "Converts a Clojure problem map into {:problem GenericProblem :minimizing? bool :soft-entries [[name obj] ...]}."
  [{:keys [goal init score score-delta hard-constraints soft-constraints] :as prob}]
  (when-not (#{:minimize :maximize} goal)
    (throw (ex-info "Problem :goal must be :minimize or :maximize" {:goal goal})))
  (when-not (contains? prob :init)
    (throw (ex-info "Problem must specify :init (a 0-arity fn or fixed starting solution)" {})))
  (when-not (fn? score)
    (throw (ex-info "Problem must specify a :score function" {:score score})))
  (let [minimizing? (= goal :minimize)
        objective (build-objective minimizing? score score-delta)
        generator (if (fn? init)
                    (reify RandomSolutionGenerator
                      (create [_ _rnd _data]
                        (Solution. (init))))
                    (reify RandomSolutionGenerator
                      (create [_ _rnd _data]
                        (Solution. init))))
        gp (GenericProblem. nil objective generator)
        soft-entries (mapv (fn [idx sc]
                             (let [cname (or (:name sc) (keyword (str "soft-" idx)))
                                   cobj (build-soft-constraint sc)]
                               (.addPenalizingConstraint gp cobj)
                               [cname cobj]))
                           (range)
                           soft-constraints)]
    (doseq [hc hard-constraints]
      (.addMandatoryConstraint gp (build-hard-constraint hc)))
    {:problem gp
     :minimizing? minimizing?
     :soft-entries soft-entries}))

;; ---------------------------------------------------------------------------
;; Tabu memory (all 5 formats + fixed or [min max] randomized tenure)
;; ---------------------------------------------------------------------------

(defn- fn-arities [f]
  (let [methods (.getDeclaredMethods (class f))]
    (reduce (fn [acc ^java.lang.reflect.Method m]
              (if (= "invoke" (.getName m))
                (conj acc (alength (.getParameterTypes m)))
                acc))
            #{}
            methods)))

(defn- make-tenure-fn [tabu-size]
  (cond
    (nil? tabu-size)
    {:tenure-fn (constantly 10) :max-tenure 10 :fixed? true}

    (integer? tabu-size)
    (do
      (when (<= tabu-size 0)
        (throw (ex-info ":tabu-size must be > 0" {:tabu-size tabu-size})))
      {:tenure-fn (constantly (long tabu-size)) :max-tenure (long tabu-size) :fixed? true})

    (and (vector? tabu-size) (= 2 (count tabu-size)))
    (let [[lo hi] tabu-size
          lo (long lo)
          hi (long hi)]
      (when (or (<= lo 0) (> lo hi))
        (throw (ex-info ":tabu-size [min max] must satisfy 0 < min <= max"
                        {:tabu-size tabu-size})))
      (let [span (inc (- hi lo))]
        {:tenure-fn (fn ^long [] (+ lo (.nextLong (ThreadLocalRandom/current) span)))
         :max-tenure hi
         :fixed? false}))

    :else
    (throw (ex-info ":tabu-size must be a positive integer or [min max] vector"
                    {:tabu-size tabu-size}))))

(defn- make-attribute-tabu-memory
  [tenure-fn ^long max-tenure record-fn check-fn]
  (let [v-step (volatile! 0)
        v-expires (volatile! {})
        prune-threshold (max 64 (* 4 max-tenure))]
    (reify TabuMemory
      (isTabu [_ move cur-sol]
        (let [step (long @v-step)
              expires @v-expires
              attrs (check-fn move cur-sol)]
          (boolean
           (some (fn [a]
                   (when-let [exp (get expires a)]
                     (> (long exp) step)))
                 attrs))))
      (registerVisitedSolution [_ visited-sol applied-move]
        (when applied-move
          (let [step (long (vswap! v-step inc))
                tenure (long (tenure-fn))
                exp (+ step tenure)
                attrs (record-fn applied-move visited-sol)
                updated (reduce (fn [m a] (assoc m a exp)) @v-expires attrs)
                cleaned (if (> (count updated) prune-threshold)
                          (into {} (filter (fn [[_ e]] (> (long e) step))) updated)
                          updated)]
            (vreset! v-expires cleaned))))
      (clear [_]
        (vreset! v-step 0)
        (vreset! v-expires {})))))

(defn build-tabu-memory
  "Constructs a JAMES TabuMemory from {:tabu-size ... :tabu ...}."
  [{:keys [tabu-size tabu]}]
  (let [{:keys [tenure-fn max-tenure fixed?]} (make-tenure-fn tabu-size)]
    (cond
      ;; Raw JAMES TabuMemory escape hatch
      (instance? TabuMemory tabu)
      tabu

      ;; Default: Full-solution memory
      (nil? tabu)
      (if fixed?
        (FullTabuMemory. (int max-tenure))
        ;; Randomized tenure over full solutions
        (make-attribute-tabu-memory
         tenure-fn max-tenure
         (fn [_applied-move ^Solution visited-sol] [(.-undo visited-sol)])
         (fn [^WrapMove cand-move ^Solution cur-sol]
           [(p/apply-move (.-move cand-move) (.-o cur-sol))])))

      ;; Function form: 1-arity (move-only, no apply-move) or 2-arity (prev-sol / next-sol)
      (fn? tabu)
      (let [arities (fn-arities tabu)]
        (cond
          (and (contains? arities 1) (not (contains? arities 2)))
          (make-attribute-tabu-memory
           tenure-fn max-tenure
           (fn [^WrapMove applied-move _visited-sol]
             (tabu (p/unwrap-move (.-move applied-move))))
           (fn [^WrapMove cand-move _cur-sol]
             (tabu (p/unwrap-move (.-move cand-move)))))

          (or (contains? arities 2) (empty? arities))
          (make-attribute-tabu-memory
           tenure-fn max-tenure
           (fn [^WrapMove applied-move ^Solution visited-sol]
             (tabu (p/unwrap-move (.-move applied-move)) (.-undo visited-sol)))
           (fn [^WrapMove cand-move ^Solution cur-sol]
             (let [raw-m (.-move cand-move)
                   next-s (p/apply-move raw-m (.-o cur-sol))]
               (tabu (p/unwrap-move raw-m) next-s))))

          :else
          (throw (ex-info ":tabu function must accept 1 arg [move] or 2 args [move sol]"
                          {:arities arities}))))

      ;; Map form: either {:record ... :check ...} or {:init ... :tabu? ... :register ...}
      (map? tabu)
      (cond
        (contains? tabu :record)
        (let [rec-fn (:record tabu)
              chk-fn (or (:check tabu) rec-fn)]
          (when-not (fn? rec-fn)
            (throw (ex-info ":tabu :record must be a function [move prev-sol]" {:tabu tabu})))
          (when-not (fn? chk-fn)
            (throw (ex-info ":tabu :check must be a function [move cur-sol]" {:tabu tabu})))
          (make-attribute-tabu-memory
           tenure-fn max-tenure
           (fn [^WrapMove applied-move ^Solution visited-sol]
             (rec-fn (p/unwrap-move (.-move applied-move)) (.-undo visited-sol)))
           (fn [^WrapMove cand-move ^Solution cur-sol]
             (chk-fn (p/unwrap-move (.-move cand-move)) (.-o cur-sol)))))

        (and (contains? tabu :tabu?) (contains? tabu :register))
        (let [init-spec (:init tabu)
              init-val (fn [] (if (fn? init-spec) (init-spec) init-spec))
              tabu?-fn (:tabu? tabu)
              reg-fn (:register tabu)
              v-mem (volatile! (init-val))]
          (reify TabuMemory
            (isTabu [_ move cur-sol]
              (boolean
               (tabu?-fn @v-mem
                         (p/unwrap-move (.-move ^WrapMove move))
                         (.-o ^Solution cur-sol))))
            (registerVisitedSolution [_ visited-sol applied-move]
              (when applied-move
                (vreset! v-mem
                         (reg-fn @v-mem
                                 (p/unwrap-move (.-move ^WrapMove applied-move))
                                 (.-undo ^Solution visited-sol)
                                 (.-o ^Solution visited-sol)))))
            (clear [_]
              (vreset! v-mem (init-val)))))

        :else
        (throw (ex-info "Invalid :tabu map: expected {:record ... :check ...} or {:init ... :tabu? ... :register ...}"
                        {:keys (keys tabu)})))

      :else
      (throw (ex-info "Invalid :tabu option: expected fn, map, or JAMES TabuMemory"
                      {:tabu tabu})))))

;; ---------------------------------------------------------------------------
;; Time parsing & Stop Criteria
;; ---------------------------------------------------------------------------

(def ^:private unit->nanos
  {:nanosecond   1.0
   :nanoseconds  1.0
   :ns           1.0
   :microsecond  1e3
   :microseconds 1e3
   :us           1e3
   :millisecond  1e6
   :milliseconds 1e6
   :ms           1e6
   :second       1e9
   :seconds      1e9
   :s            1e9
   :minute       6e10
   :minutes      6e10
   :m            6e10
   :hour         3.6e12
   :hours        3.6e12
   :h            3.6e12
   :day          8.64e13
   :days         8.64e13
   :d            8.64e13})

(defn parse-duration-ms
  "Parses a duration spec — either a bare number (defaulting to seconds) or
   a [value unit-kw] vector — into a positive number of milliseconds."
  ^long [spec]
  (let [ms (cond
             (number? spec)
             (* (double spec) 1000.0)

             (and (vector? spec) (= 2 (count spec)))
             (let [[n unit] spec
                   factor (get unit->nanos unit)]
               (when-not (number? n)
                 (throw (ex-info "Duration value must be a number" {:spec spec})))
               (when-not factor
                 (throw (ex-info (str "Unknown time unit: " unit) {:spec spec :unit unit})))
               (/ (* (double n) (double factor)) 1e6))

             :else
             (throw (ex-info "Duration must be a number (seconds) or [number unit-kw]"
                             {:spec spec})))]
    (when (<= ms 0.0)
      (throw (ex-info "Duration must be > 0" {:spec spec})))
    (max 1 (Math/round (double ms)))))

(defn attach-stop-criteria!
  "Attaches JAMES StopCriteria and fast listener short-circuits to `search`."
  [^Search search stop-map minimizing?]
  (when (seq stop-map)
    (let [{:keys [max-runtime max-time-without-improvement
                  max-steps max-steps-without-improvement
                  min-delta target-score]} stop-map
          valid-keys #{:max-runtime :max-time-without-improvement
                       :max-steps :max-steps-without-improvement
                       :min-delta :target-score}]
      (doseq [k (keys stop-map)]
        (when-not (valid-keys k)
          (throw (ex-info (str "Unknown :stop criterion key: " k) {:key k :stop stop-map}))))
      (when max-runtime
        (.addStopCriterion search (MaxRuntime. (parse-duration-ms max-runtime) TimeUnit/MILLISECONDS)))
      (when max-time-without-improvement
        (.addStopCriterion search (MaxTimeWithoutImprovement.
                                   (parse-duration-ms max-time-without-improvement)
                                   TimeUnit/MILLISECONDS)))
      (when max-steps
        (when (<= (long max-steps) 0)
          (throw (ex-info ":max-steps must be > 0" {:max-steps max-steps})))
        (.addStopCriterion search (MaxSteps. (long max-steps))))
      (when max-steps-without-improvement
        (when (<= (long max-steps-without-improvement) 0)
          (throw (ex-info ":max-steps-without-improvement must be > 0"
                          {:max-steps-without-improvement max-steps-without-improvement})))
        (.addStopCriterion search (MaxStepsWithoutImprovement. (long max-steps-without-improvement))))
      (when min-delta
        (when (<= (double min-delta) 0.0)
          (throw (ex-info ":min-delta must be > 0" {:min-delta min-delta})))
        (.addStopCriterion search (MinDelta. (double min-delta))))
      (when (some? target-score)
        (let [target (double target-score)
              hit? (if minimizing?
                     (fn [^double v] (<= v target))
                     (fn [^double v] (>= v target)))]
          (.addStopCriterion
           search
           (reify StopCriterion
             (searchShouldStop [_ s]
               (boolean
                (when-let [ev (.getBestSolutionEvaluation s)]
                  (let [val (.getBestSolutionValidation s)]
                    (and (or (nil? val) (.passed val))
                         (hit? (.getValue ev)))))))))
          ;; Immediate short-circuit when newBestSolution hits target
          (.addSearchListener
           search
           (reify SearchListener
             (newBestSolution [_ s _sol ev val]
               (when (and ev (or (nil? val) (.passed val)) (hit? (.getValue ev)))
                 (.stop s)))))))
      ;; Fast listener check for exact step limits so we don't overshoot between checker ticks
      (when (or max-steps max-steps-without-improvement)
        (let [ms-limit (when max-steps (long max-steps))
              mswi-limit (when max-steps-without-improvement (long max-steps-without-improvement))]
          (.addSearchListener
           search
           (reify SearchListener
             (stepCompleted [_ s num-steps]
               (when (or (and ms-limit (>= num-steps ms-limit))
                         (and mswi-limit (>= (.getStepsWithoutImprovement s) mswi-limit)))
                 (.stop s)))))))
      ;; Poll frequently (15 ms) so short time limits are responsive
      (.setStopCriterionCheckPeriod search 15 TimeUnit/MILLISECONDS))))

;; ---------------------------------------------------------------------------
;; Automatic Temperature Calibration
;; ---------------------------------------------------------------------------

(defn calibrate-temps
  "Samples random valid moves across initial solutions to estimate sensible
   {:min-temp ... :max-temp ... :temp ...} bounds for temperature-based strategies."
  [^GenericProblem gp ^Neighbourhood j-neigh minimizing? fixed-init?]
  (let [rnd (ThreadLocalRandom/current)
        num-starts (if fixed-init? 1 5)
        samples-per-start (if fixed-init? 400 100)
        deltas (ArrayList.)]
    (dotimes [_ num-starts]
      (let [^Solution cur (.createRandomSolution gp rnd)
            cur-val (.validate gp cur)
            cur-eval (.evaluate gp cur)
            cur-v (.getValue cur-eval)]
        (when (.passed cur-val)
          (dotimes [_ samples-per-start]
            (when-let [mv (.getRandomMove j-neigh cur rnd)]
              (let [nv (.validate gp mv cur cur-val)]
                (when (.passed nv)
                  (let [ne (.evaluate gp mv cur cur-eval)
                        nv-score (.getValue ne)
                        ;; Positive value means a worsening move
                        worsening (if minimizing?
                                    (- nv-score cur-v)
                                    (- cur-v nv-score))]
                    (when (and (Double/isFinite worsening) (> worsening 0.0))
                      (.add deltas worsening))))))))))
    (if (.isEmpty deltas)
      {:min-temp 1e-4 :max-temp 1.0 :temp 0.01}
      (let [arr (double-array (.size deltas))]
        (dotimes [i (alength arr)]
          (aset arr i (double (.get deltas i))))
        (java.util.Arrays/sort arr)
        (let [cnt (alength arr)
              p75 (aget arr (min (dec cnt) (int (* 0.75 cnt))))
              p5  (aget arr (min (dec cnt) (int (* 0.05 cnt))))
              max-temp (max 1e-6 (/ (- p75) (Math/log 0.8)))
              raw-min (/ (- p5) (Math/log 0.01))
              min-temp (min (* 1e-3 max-temp) (max 1e-9 raw-min))
              metro-temp (Math/sqrt (* min-temp max-temp))]
          {:min-temp min-temp
           :max-temp max-temp
           :temp metro-temp})))))

;; ---------------------------------------------------------------------------
;; Search Strategy Construction
;; ---------------------------------------------------------------------------

(def ^:const non-terminating-strategies
  #{:random-descent :parallel-tempering :simulated-annealing
    :metropolis :tabu :vns :random-search})

(defn- require-random-move! [strategy neigh]
  (when-not neigh
    (throw (ex-info (str "Strategy " strategy " requires :neighborhood") {:strategy strategy})))
  (when-not (n/has-random-move? neigh)
    (throw (ex-info (str "Strategy " strategy " requires a neighborhood supporting :random-move (or :random-neighbor)")
                    {:strategy strategy}))))

(defn- require-all-moves! [strategy neigh]
  (when-not neigh
    (throw (ex-info (str "Strategy " strategy " requires :neighborhood") {:strategy strategy})))
  (when-not (n/has-all-moves? neigh)
    (throw (ex-info (str "Strategy " strategy " requires a neighborhood supporting :all-moves (or :all-neighbors)")
                    {:strategy strategy}))))

(defn- build-solution-iterator [solutions-seq]
  (let [v-seq (volatile! (seq solutions-seq))]
    (reify SolutionIterator
      (hasNext [_] (boolean (seq @v-seq)))
      (next [_]
        (let [s @v-seq]
          (when-not s
            (throw (java.util.NoSuchElementException. "No more solutions in :solutions-seq")))
          (vreset! v-seq (next s))
          (Solution. (first s)))))))

(declare build-search)

(defn build-search
  "Constructs a JAMES Search for `problem-bundle` and `opts`.
   Returns {:search Search, :calibrated-temps ... (optional)}."
  [{:keys [^GenericProblem problem minimizing?] :as problem-bundle}
   fixed-init?
   opts]
  (let [strategy (or (:strategy opts) :random-descent)
        neigh (:neighborhood opts)
        sname (or (:name opts) (name strategy))]
    (case strategy
      :random-descent
      (do
        (require-random-move! strategy neigh)
        {:search (RandomDescent. sname problem (build-neighborhood neigh))})

      :steepest-descent
      (do
        (require-all-moves! strategy neigh)
        {:search (SteepestDescent. sname problem (build-neighborhood neigh))})

      :metropolis
      (do
        (require-random-move! strategy neigh)
        (let [j-neigh (build-neighborhood neigh)
              explicit-temp (:temp opts)
              cal (when (nil? explicit-temp)
                    (calibrate-temps problem j-neigh minimizing? fixed-init?))
              temp (double (or explicit-temp (:temp cal)))]
          (cond-> {:search (MetropolisSearch. sname problem j-neigh temp)}
            cal (assoc :calibrated-temps {:temp temp}))))

      :simulated-annealing
      (do
        (require-random-move! strategy neigh)
        (let [j-neigh (build-neighborhood neigh)
              need-cal? (or (nil? (:min-temp opts)) (nil? (:max-temp opts)))
              cal (when need-cal?
                    (calibrate-temps problem j-neigh minimizing? fixed-init?))
              min-t (double (or (:min-temp opts) (:min-temp cal)))
              max-t (double (or (:max-temp opts) (:max-temp cal)))
              [min-t max-t] (if (> min-t max-t) [max-t min-t] [min-t max-t])
              stop-map (:stop opts)
              max-steps (long (or (:max-steps stop-map) 0))
              max-rt-ms (long (if-let [rt (:max-runtime stop-map)]
                                (parse-duration-ms rt)
                                0))
              cooling (double (or (:cooling opts) 0.0))]
          (cond-> {:search (SimulatedAnnealing. sname problem j-neigh
                                                min-t max-t max-steps max-rt-ms cooling)}
            cal (assoc :calibrated-temps {:min-temp min-t :max-temp max-t}))))

      :parallel-tempering
      (do
        (require-random-move! strategy neigh)
        (let [j-neigh (build-neighborhood neigh)
              replicas (int (or (:replicas opts) 8))
              need-cal? (or (nil? (:min-temp opts)) (nil? (:max-temp opts)))
              cal (when need-cal?
                    (calibrate-temps problem j-neigh minimizing? fixed-init?))
              min-t (double (or (:min-temp opts) (:min-temp cal)))
              max-t (double (or (:max-temp opts) (:max-temp cal)))
              [min-t max-t] (if (>= min-t max-t) [(* 0.1 max-t) max-t] [min-t max-t])
              pt (ParallelTempering. problem j-neigh replicas min-t max-t)]
          (when-let [rs (:replica-steps opts)]
            (.setReplicaSteps pt (long rs)))
          (cond-> {:search pt}
            cal (assoc :calibrated-temps {:min-temp min-t :max-temp max-t}))))

      :tabu
      (do
        (require-all-moves! strategy neigh)
        (let [j-neigh (build-neighborhood neigh)
              tmem (build-tabu-memory opts)
              search (if (:first-improvement? opts)
                       (FirstImprovementTabuSearch. sname problem j-neigh tmem)
                       (TabuSearch. sname problem j-neigh tmem))]
          {:search search}))

      :vnd
      (let [neighs (:neighborhoods opts)]
        (when-not (seq neighs)
          (throw (ex-info "Strategy :vnd requires a non-empty :neighborhoods vector" {:opts opts})))
        (doseq [nb neighs]
          (require-all-moves! :vnd nb))
        (let [j-neighs (ArrayList. ^Collection (mapv build-neighborhood neighs))]
          {:search (VariableNeighbourhoodDescent. sname problem j-neighs)}))

      :vns
      (let [shaking (:shaking opts)
            ls-opts (:local-search opts)]
        (when-not (seq shaking)
          (throw (ex-info "Strategy :vns requires a non-empty :shaking vector of neighborhoods"
                          {:opts opts})))
        (doseq [nb shaking]
          (require-random-move! :vns nb))
        (let [j-shaking (ArrayList. ^Collection (mapv build-neighborhood shaking))
              eff-ls-opts (merge (when neigh {:neighborhood neigh})
                                 (or ls-opts {:strategy :steepest-descent}))
              factory (reify LocalSearchFactory
                        (create [_ _p]
                          (let [{:keys [search]} (build-search problem-bundle fixed-init? eff-ls-opts)]
                            (when-not (instance? LocalSearch search)
                              (throw (ex-info ":vns :local-search must be a local search strategy"
                                              {:local-search eff-ls-opts})))
                            (attach-stop-criteria! search (:stop eff-ls-opts) minimizing?)
                            ^LocalSearch search)))]
          {:search (VariableNeighbourhoodSearch. sname problem j-shaking factory)}))

      :piped
      (let [stages (:stages opts)]
        (when-not (seq stages)
          (throw (ex-info "Strategy :piped requires a non-empty :stages vector" {:opts opts})))
        (let [built-stages (mapv (fn [st]
                                   (let [eff (merge (when neigh {:neighborhood neigh}) st)
                                         res (build-search problem-bundle fixed-init? eff)
                                         ^Search s (:search res)]
                                     (when-not (instance? LocalSearch s)
                                       (throw (ex-info "Each stage in :piped must be a local search strategy"
                                                       {:stage st})))
                                     (attach-stop-criteria! s (:stop eff) minimizing?)
                                     (assoc res :opts eff)))
                                 stages)
              j-stages (ArrayList. ^Collection (mapv :search built-stages))
              cals (keep :calibrated-temps built-stages)]
          (cond-> {:search (PipedLocalSearch. sname problem j-stages)
                   :built-stages built-stages}
            (seq cals) (assoc :calibrated-temps (vec cals)))))

      :random-search
      {:search (RandomSearch. sname problem)}

      :exhaustive
      (let [sols (:solutions-seq opts)]
        (when-not (contains? opts :solutions-seq)
          (throw (ex-info "Strategy :exhaustive requires :solutions-seq" {:opts opts})))
        {:search (ExhaustiveSearch. sname problem (build-solution-iterator sols))})

      (throw (ex-info (str "Unknown :strategy " strategy)
                      {:strategy strategy
                       :supported [:random-descent :steepest-descent :parallel-tempering
                                   :simulated-annealing :metropolis :tabu :vnd :vns
                                   :piped :random-search :exhaustive]})))))

;; ---------------------------------------------------------------------------
;; Snapshot extraction
;; ---------------------------------------------------------------------------

(defn live-stats
  "Reads live counters from a JAMES Search safely (clamping negative pre-start values to 0)."
  [^Search search]
  (let [rt (max 0 (.getRuntime search))
        twi (max 0 (.getTimeWithoutImprovement search))
        steps (max 0 (.getSteps search))
        base {:runtime-ms rt
              :time-since-improvement-ms twi
              :steps steps}]
    (if (instance? NeighbourhoodSearch search)
      (assoc base
             :accepted-moves (.getNumAcceptedMoves ^NeighbourhoodSearch search)
             :rejected-moves (.getNumRejectedMoves ^NeighbourhoodSearch search))
      base)))

(defn status->kw [^SearchStatus st]
  (condp = st
    SearchStatus/IDLE :idle
    SearchStatus/INITIALIZING :initializing
    SearchStatus/RUNNING :running
    SearchStatus/TERMINATING :terminating
    SearchStatus/DISPOSED :disposed
    :unknown))
