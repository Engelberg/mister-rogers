(ns mister-rogers.james
  "Internal bridge between Mister Rogers's declarative Clojure API and the
   Java JAMES (org.jamesframework) execution engine."
  (:require [mister-rogers.protocols :as p]
            [mister-rogers.neighborhood :as n])
  (:import [clojure.lang RestFn Util Var]
           [io.github.engelberg.mister_rogers
            FirstImprovementTabuSearch SafeParallelTempering SafeSteepestDescent
            SafeTabuSearch SafeVariableNeighbourhoodDescent
            SafeVariableNeighbourhoodSearch SimulatedAnnealing Solution]
           [java.math BigDecimal]
           [java.util ArrayList Collection]
           [java.util.concurrent ThreadLocalRandom TimeUnit]
           [java.util.function Consumer Supplier]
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
            MetropolisSearch PipedLocalSearch RandomDescent RandomSearch]
           [org.jamesframework.core.search.algo.exh ExhaustiveSearch SolutionIterator]
           [org.jamesframework.core.search.algo.tabu TabuMemory]
           [org.jamesframework.core.search.listeners SearchListener]
           [org.jamesframework.core.search.neigh Move Neighbourhood]
           [org.jamesframework.core.search.status SearchStatus]
           [org.jamesframework.core.search.stopcriteria
            MaxRuntime MaxSteps MaxStepsWithoutImprovement
            MaxTimeWithoutImprovement MinDelta StopCriterion]))

;; ---------------------------------------------------------------------------
;; Search-thread marker & dynamic binding frame propagation
;; ---------------------------------------------------------------------------

(def ^ThreadLocal in-search-thread?
  (ThreadLocal/withInitial (reify Supplier (get [_] Boolean/FALSE))))

;; ---------------------------------------------------------------------------
;; Error interception helper (ensures JAMES exits cleanly & disposes pools)
;; ---------------------------------------------------------------------------

(defn make-error-ctx []
  {:v-error       (volatile! nil)
   :v-search      (volatile! nil)
   :binding-frame (Var/cloneThreadBindingFrame)})

(defn record-error!
  "Records the first Throwable on error-ctx and cooperatively stops the active JAMES search
   so its stop-criterion checker and any replica thread pools shut down cleanly."
  [{:keys [v-error v-search]} ^Throwable t]
  (when (nil? @v-error)
    (vreset! v-error t))
  (when-let [^Search s @v-search]
    (try (.stop s) (catch Throwable _)))
  nil)

(defn- failed? [{:keys [v-error]}]
  (some? @v-error))

;; ---------------------------------------------------------------------------
;; Evaluation & Validation wrappers (preserving exact Clojure numeric types)
;; ---------------------------------------------------------------------------

(deftype WrapEvaluation [raw ^double dval]
  Evaluation
  (getValue [_] dval))

(defn wrap-evaluation ^WrapEvaluation [raw]
  (let [v (p/eval-value raw)
        d (double v)]
    (when-not (Double/isFinite d)
      (throw (ex-info "Objective :score must return a finite number (got NaN or Infinity)"
                      {:score v :evaluation raw})))
    (WrapEvaluation. raw d)))

(deftype WrapPenalizingValidation [raw-penalty ^double dval]
  PenalizingValidation
  (passed [_] (<= dval 0.0))
  (getPenalty [_] (if (> dval 0.0) dval 0.0)))

(defn wrap-penalizing-validation ^WrapPenalizingValidation [raw]
  (when-not (number? raw)
    (throw (ex-info "Soft constraint :penalty must return a number" {:returned raw})))
  (let [d (double raw)]
    (when-not (Double/isFinite d)
      (throw (ex-info "Soft constraint :penalty must return a finite number (got NaN or Infinity)"
                      {:returned raw})))
    ;; Preserve the exact raw nonnegative numeric value (including 0M and tiny positive
    ;; BigDecimals like 1e-330M that underflow to 0.0 as double); only normalize negative values.
    (if (< d 0.0)
      (WrapPenalizingValidation. (if (integer? raw) 0 0.0) 0.0)
      (WrapPenalizingValidation. raw d))))

(defn- exact-add [a b]
  (if (or (and (instance? BigDecimal a) (ratio? b))
          (and (ratio? a) (instance? BigDecimal b)))
    (+' (rationalize a) (rationalize b))
    (+' a b)))

(defn- exact-sub [a b]
  (if (or (and (instance? BigDecimal a) (ratio? b))
          (and (ratio? a) (instance? BigDecimal b)))
    (-' (rationalize a) (rationalize b))
    (-' a b)))

(defn extract-score-and-penalties
  "Extracts exact Clojure {:score ... :evaluation ... :penalties ...} from a JAMES Evaluation,
   using promoting arithmetic (+' / -') and BigDecimal/Ratio rationalization."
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
          [penalties total-pen]
          (reduce (fn [[pmap tot] [cname cobj]]
                    (let [pv (.getPenalizingValidation pe cobj)
                          pnum (cond
                                 (nil? pv) 0
                                 (instance? WrapPenalizingValidation pv)
                                 (.-raw-penalty ^WrapPenalizingValidation pv)
                                 :else (.getPenalty ^PenalizingValidation pv))]
                      [(assoc pmap cname pnum) (exact-add tot pnum)]))
                  [{} 0]
                  soft-entries)
          score (if minimizing?
                  (exact-add base-num total-pen)
                  (exact-sub base-num total-pen))]
      {:score score
       :evaluation base-raw
       :penalties penalties})

    :else
    (let [v (.getValue ^Evaluation eval)]
      {:score v :evaluation v})))

;; ---------------------------------------------------------------------------
;; Move & Neighborhood wrappers
;; ---------------------------------------------------------------------------

(deftype WrapMove [move error-ctx]
  Move
  (apply [_ solution]
    (let [^Solution s solution
          prev (.-o s)]
      (set! (.-undo s) prev)
      (when-not (and error-ctx (failed? error-ctx))
        (try
          (set! (.-o s) (p/apply-move move prev))
          (catch Throwable t
            (if error-ctx
              (record-error! error-ctx t)
              (throw t)))))))
  (undo [_ solution]
    (let [^Solution s solution]
      (set! (.-o s) (.-undo s))))
  Object
  ;; Compare both `move` (without unwrapping BoundMove) AND `(n/move-type move)`
  ;; (which respects explicit :move-type metadata overrides on IMove records!).
  (equals [this other]
    (cond
      (identical? this other) true
      (instance? WrapMove other)
      (let [om (.-move ^WrapMove other)]
        (and (= (n/move-type move) (n/move-type om))
             (Util/equiv move om)))
      :else false))
  (hashCode [_]
    (unchecked-int
     (+ (* 31 (Util/hasheq (n/move-type move)))
        (Util/hasheq move))))
  (toString [_]
    (str (p/unwrap-move move))))

(defn build-neighborhood
  "Wraps a Clojure neighborhood (built-in or custom map) as a JAMES Neighbourhood.
   When `error-ctx` is provided, exceptions are captured and trigger clean search stop."
  ([neigh] (build-neighborhood neigh nil))
  ([neigh error-ctx]
   (let [norm (n/normalize-neighborhood neigh)
         v-error (when error-ctx (:v-error error-ctx))]
     (reify Neighbourhood
       (getRandomMove [_ solution _rnd]
         (if (and v-error @v-error)
           nil
           (try
             (when-let [m (p/random-move norm (.-o ^Solution solution))]
               (WrapMove. m error-ctx))
             (catch Throwable t
               (if error-ctx
                 (do (record-error! error-ctx t) nil)
                 (throw t))))))
       (getAllMoves [_ solution]
         (if (and v-error @v-error)
           (ArrayList.)
           (try
             (let [ms (p/all-moves norm (.-o ^Solution solution))
                   out (ArrayList.)]
               (doseq [m ms]
                 (.add out (WrapMove. m error-ctx)))
               out)
             (catch Throwable t
               (if error-ctx
                 (do (record-error! error-ctx t) (ArrayList.))
                 (throw t))))))))))

;; ---------------------------------------------------------------------------
;; Problem validation & wrapper
;; ---------------------------------------------------------------------------

(defn validate-problem!
  "Validates a problem map upfront on the calling thread."
  [{:keys [goal score hard-constraints soft-constraints] :as prob}]
  (when-not (map? prob)
    (throw (ex-info "Problem must be a map" {:problem prob})))
  (when-not (#{:minimize :maximize} goal)
    (throw (ex-info "Problem :goal must be :minimize or :maximize" {:goal goal})))
  (when-not (contains? prob :init)
    (throw (ex-info "Problem must specify :init (a 0-arity fn or fixed starting solution)" {})))
  (when-not (fn? score)
    (throw (ex-info "Problem must specify a :score function" {:score score})))
  (doseq [hc hard-constraints]
    (when-not (fn? (:check hc))
      (throw (ex-info "Hard constraint must define a :check function" {:constraint hc}))))
  (let [seen (volatile! #{})]
    (doseq [[idx sc] (map-indexed vector soft-constraints)]
      (when-not (fn? (:penalty sc))
        (throw (ex-info "Soft constraint must define a :penalty function" {:constraint sc})))
      (let [cname (or (:name sc) (keyword (str "soft-" idx)))]
        (when (contains? @seen cname)
          (throw (ex-info (str "Duplicate soft constraint :name " cname
                               " (names must be unique across all soft constraints)")
                          {:name cname :index idx})))
        (vswap! seen conj cname)))))

(defn- build-objective [minimizing? score-fn score-delta-fn error-ctx]
  (let [min? (boolean minimizing?)
        safe-eval (WrapEvaluation. 0.0 0.0)
        v-error (when error-ctx (:v-error error-ctx))]
    (if score-delta-fn
      (reify Objective
        (isMinimizing [_] min?)
        (evaluate [_ solution _data]
          (if (and v-error @v-error)
            safe-eval
            (try
              (wrap-evaluation (score-fn (.-o ^Solution solution)))
              (catch Throwable t
                (if error-ctx
                  (do (record-error! error-ctx t) safe-eval)
                  (throw t))))))
        (evaluate [_ move cur-sol cur-eval _data]
          (if (and v-error @v-error)
            safe-eval
            (try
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
                   (score-fn (p/apply-move raw-move cur-s)))))
              (catch Throwable t
                (if error-ctx
                  (do (record-error! error-ctx t) safe-eval)
                  (throw t)))))))
      (reify Objective
        (isMinimizing [_] min?)
        (evaluate [_ solution _data]
          (if (and v-error @v-error)
            safe-eval
            (try
              (wrap-evaluation (score-fn (.-o ^Solution solution)))
              (catch Throwable t
                (if error-ctx
                  (do (record-error! error-ctx t) safe-eval)
                  (throw t))))))))))

(defn- build-hard-constraint [{:keys [check check-delta]} error-ctx]
  (let [v-error (when error-ctx (:v-error error-ctx))]
    (if check-delta
      (reify Constraint
        (validate [_ solution _data]
          (if (and v-error @v-error)
            SimpleValidation/FAILED
            (try
              (if (check (.-o ^Solution solution))
                SimpleValidation/PASSED
                SimpleValidation/FAILED)
              (catch Throwable t
                (if error-ctx
                  (do (record-error! error-ctx t) SimpleValidation/FAILED)
                  (throw t))))))
        (validate [_ move cur-sol cur-val _data]
          (if (and v-error @v-error)
            SimpleValidation/FAILED
            (try
              (let [user-move (p/unwrap-move (.-move ^WrapMove move))]
                (if (check-delta user-move (.-o ^Solution cur-sol) (.passed ^Validation cur-val))
                  SimpleValidation/PASSED
                  SimpleValidation/FAILED))
              (catch Throwable t
                (if error-ctx
                  (do (record-error! error-ctx t) SimpleValidation/FAILED)
                  (throw t)))))))
      (reify Constraint
        (validate [_ solution _data]
          (if (and v-error @v-error)
            SimpleValidation/FAILED
            (try
              (if (check (.-o ^Solution solution))
                SimpleValidation/PASSED
                SimpleValidation/FAILED)
              (catch Throwable t
                (if error-ctx
                  (do (record-error! error-ctx t) SimpleValidation/FAILED)
                  (throw t))))))))))

(defn- build-soft-constraint [{:keys [penalty penalty-delta]} error-ctx]
  (let [safe-pv (WrapPenalizingValidation. 0 0.0)
        v-error (when error-ctx (:v-error error-ctx))]
    (if penalty-delta
      (reify PenalizingConstraint
        (validate [_ solution _data]
          (if (and v-error @v-error)
            safe-pv
            (try
              (wrap-penalizing-validation (penalty (.-o ^Solution solution)))
              (catch Throwable t
                (if error-ctx
                  (do (record-error! error-ctx t) safe-pv)
                  (throw t))))))
        (validate [_ move cur-sol cur-val _data]
          (if (and v-error @v-error)
            safe-pv
            (try
              (let [user-move (p/unwrap-move (.-move ^WrapMove move))
                    cur-pen (if (instance? WrapPenalizingValidation cur-val)
                              (.-raw-penalty ^WrapPenalizingValidation cur-val)
                              (.getPenalty ^PenalizingValidation cur-val))]
                (wrap-penalizing-validation
                 (penalty-delta user-move (.-o ^Solution cur-sol) cur-pen)))
              (catch Throwable t
                (if error-ctx
                  (do (record-error! error-ctx t) safe-pv)
                  (throw t)))))))
      (reify PenalizingConstraint
        (validate [_ solution _data]
          (if (and v-error @v-error)
            safe-pv
            (try
              (wrap-penalizing-validation (penalty (.-o ^Solution solution)))
              (catch Throwable t
                (if error-ctx
                  (do (record-error! error-ctx t) safe-pv)
                  (throw t))))))))))

(defn- wrap-problem-finite
  "Wraps a GenericProblem with soft constraints to guarantee that combined
   penalized evaluations remain finite doubles (catching overflow to Infinity)."
  [^GenericProblem gp error-ctx]
  (let [safe-eval (WrapEvaluation. 0.0 0.0)
        check-finite (fn [^Evaluation ev]
                       (let [v (.getValue ev)]
                         (if (Double/isFinite v)
                           ev
                           (let [ex (ex-info "Combined objective + soft-constraint penalties overflowed to non-finite double"
                                             {:value v})]
                             (if error-ctx
                               (do (record-error! error-ctx ex) safe-eval)
                               (throw ex))))))]
    (reify Problem
      (evaluate [_ sol]
        (check-finite (.evaluate gp sol)))
      (evaluate [_ move cur-sol cur-eval]
        (check-finite (.evaluate gp move cur-sol cur-eval)))
      (validate [_ sol]
        (.validate gp sol))
      (validate [_ move cur-sol cur-val]
        (.validate gp move cur-sol cur-val))
      (createRandomSolution [_ rnd]
        (.createRandomSolution gp rnd))
      (isMinimizing [_]
        (.isMinimizing gp)))))

(defn build-problem
  "Converts a Clojure problem map into {:problem Problem :minimizing? bool :soft-entries [[name obj] ...]}."
  ([prob] (build-problem prob nil))
  ([{:keys [goal init score score-delta hard-constraints soft-constraints] :as prob} error-ctx]
   (validate-problem! prob)
   (let [minimizing? (= goal :minimize)
         objective (build-objective minimizing? score score-delta error-ctx)
         generator (if (fn? init)
                     (reify RandomSolutionGenerator
                       (create [_ _rnd _data]
                         (if (and error-ctx (failed? error-ctx))
                           (Solution. nil)
                           (try
                             (Solution. (init))
                             (catch Throwable t
                               (if error-ctx
                                 (do (record-error! error-ctx t) (Solution. nil))
                                 (throw t)))))))
                     (reify RandomSolutionGenerator
                       (create [_ _rnd _data]
                         (Solution. init))))
         gp (GenericProblem. nil objective generator)
         soft-entries (mapv (fn [idx sc]
                              (let [cname (or (:name sc) (keyword (str "soft-" idx)))
                                    cobj (build-soft-constraint sc error-ctx)]
                                (.addPenalizingConstraint gp cobj)
                                [cname cobj]))
                            (range)
                            soft-constraints)]
     (doseq [hc hard-constraints]
       (.addMandatoryConstraint gp (build-hard-constraint hc error-ctx)))
     {:problem (if (seq soft-entries)
                 (wrap-problem-finite gp error-ctx)
                 gp)
      :minimizing? minimizing?
      :soft-entries soft-entries})))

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

(defn- classify-tabu-fn
  "Classifies a :tabu function as :unary or :binary, rejecting ambiguous variadic
   wrappers (like comp, partial, juxt) with a clear error message."
  [f]
  (let [arities (fn-arities f)
        variadic? (instance? RestFn f)]
    (cond
      (and (not variadic?) (= arities #{1}))
      :unary

      (and (not variadic?) (= arities #{2}))
      :binary

      :else
      (throw (ex-info (str "Ambiguous :tabu function arity (e.g. variadic/composed functions like "
                           "comp, partial, or juxt). Wrap explicitly in (fn [move] ...) for move-only "
                           "or (fn [move sol] ...) for move+solution, or use {:record ... :check ...}.")
                      {:arities arities :variadic? variadic?})))))

(defn- make-tenure-fn [tabu-size]
  (cond
    (nil? tabu-size)
    {:tenure-fn (constantly 10) :max-tenure 10}

    (integer? tabu-size)
    (do
      (when (<= tabu-size 0)
        (throw (ex-info ":tabu-size must be > 0" {:tabu-size tabu-size})))
      {:tenure-fn (constantly (long tabu-size)) :max-tenure (long tabu-size)})

    (and (vector? tabu-size) (= 2 (count tabu-size)))
    (let [[lo hi] tabu-size]
      (when-not (and (integer? lo) (integer? hi))
        (throw (ex-info ":tabu-size [min max] bounds must be integers" {:tabu-size tabu-size})))
      (let [lo (long lo)
            hi (long hi)]
        (when (or (<= lo 0) (> lo hi))
          (throw (ex-info ":tabu-size [min max] must satisfy 0 < min <= max"
                          {:tabu-size tabu-size})))
        (let [span (inc (- hi lo))]
          {:tenure-fn (fn ^long [] (+ lo (.nextLong (ThreadLocalRandom/current) span)))
           :max-tenure hi})))

    :else
    (throw (ex-info ":tabu-size must be a positive integer or [min max] vector"
                    {:tabu-size tabu-size}))))

(defn- make-attribute-tabu-memory
  [tenure-fn max-tenure record-fn check-fn error-ctx]
  (let [max-tenure (long max-tenure)
        v-step (volatile! 0)
        v-expires (volatile! {})
        prune-threshold (max 64 (* 4 max-tenure))]
    (reify TabuMemory
      (isTabu [_ move cur-sol]
        (if (and error-ctx (failed? error-ctx))
          false
          (try
            (let [step (long @v-step)
                  expires @v-expires
                  attrs (check-fn move cur-sol)]
              (boolean
               (some (fn [a]
                       (when-let [exp (get expires a)]
                         (> (long exp) step)))
                     attrs)))
            (catch Throwable t
              (if error-ctx
                (do (record-error! error-ctx t) false)
                (throw t))))))
      (registerVisitedSolution [_ visited-sol applied-move]
        (when (and applied-move (not (and error-ctx (failed? error-ctx))))
          (try
            (let [step (long (vswap! v-step inc))
                  tenure (long (tenure-fn))
                  exp (+ step tenure)
                  attrs (record-fn applied-move visited-sol)
                  updated (reduce (fn [m a] (assoc m a exp)) @v-expires attrs)
                  cleaned (if (> (count updated) prune-threshold)
                            (into {} (filter (fn [[_ e]] (> (long e) step))) updated)
                            updated)]
              (vreset! v-expires cleaned))
            (catch Throwable t
              (if error-ctx
                (record-error! error-ctx t)
                (throw t))))))
      (clear [_]
        (vreset! v-step 0)
        (vreset! v-expires {})))))

(defn build-tabu-memory
  "Constructs a JAMES TabuMemory from {:tabu-size ... :tabu ...}."
  ([opts] (build-tabu-memory opts nil))
  ([{:keys [tabu-size tabu]} error-ctx]
   (let [{:keys [tenure-fn max-tenure]} (make-tenure-fn tabu-size)]
     (cond
       ;; Raw JAMES TabuMemory escape hatch
       (instance? TabuMemory tabu)
       tabu

       ;; Default: Full-solution memory (consistent exact tenure for both fixed and [min max])
       (nil? tabu)
       (make-attribute-tabu-memory
        tenure-fn max-tenure
        (fn [_applied-move ^Solution visited-sol] [(.-undo visited-sol)])
        (fn [^WrapMove cand-move ^Solution cur-sol]
          [(p/apply-move (.-move cand-move) (.-o cur-sol))])
        error-ctx)

       ;; Function form: 1-arity (move-only, no apply-move) or 2-arity (prev-sol / next-sol)
       (fn? tabu)
       (case (classify-tabu-fn tabu)
         :unary
         (make-attribute-tabu-memory
          tenure-fn max-tenure
          (fn [^WrapMove applied-move _visited-sol]
            (tabu (p/unwrap-move (.-move applied-move))))
          (fn [^WrapMove cand-move _cur-sol]
            (tabu (p/unwrap-move (.-move cand-move))))
          error-ctx)

         :binary
         (make-attribute-tabu-memory
          tenure-fn max-tenure
          (fn [^WrapMove applied-move ^Solution visited-sol]
            (tabu (p/unwrap-move (.-move applied-move)) (.-undo visited-sol)))
          (fn [^WrapMove cand-move ^Solution cur-sol]
            (let [raw-m (.-move cand-move)
                  next-s (p/apply-move raw-m (.-o cur-sol))]
              (tabu (p/unwrap-move raw-m) next-s)))
          error-ctx))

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
              (chk-fn (p/unwrap-move (.-move cand-move)) (.-o cur-sol)))
            error-ctx))

         (and (contains? tabu :tabu?) (contains? tabu :register))
         (let [init-spec (:init tabu)
               init-val (fn [] (if (fn? init-spec) (init-spec) init-spec))
               tabu?-fn (:tabu? tabu)
               reg-fn (:register tabu)
               v-mem (volatile! (init-val))]
           (reify TabuMemory
             (isTabu [_ move cur-sol]
               (if (and error-ctx (failed? error-ctx))
                 false
                 (try
                   (boolean
                    (tabu?-fn @v-mem
                              (p/unwrap-move (.-move ^WrapMove move))
                              (.-o ^Solution cur-sol)))
                   (catch Throwable t
                     (if error-ctx
                       (do (record-error! error-ctx t) false)
                       (throw t))))))
             (registerVisitedSolution [_ visited-sol applied-move]
               (when (and applied-move (not (and error-ctx (failed? error-ctx))))
                 (try
                   (vreset! v-mem
                            (reg-fn @v-mem
                                    (p/unwrap-move (.-move ^WrapMove applied-move))
                                    (.-undo ^Solution visited-sol)
                                    (.-o ^Solution visited-sol)))
                   (catch Throwable t
                     (if error-ctx
                       (record-error! error-ctx t)
                       (throw t))))))
             (clear [_]
               (vreset! v-mem (init-val)))))

         :else
         (throw (ex-info "Invalid :tabu map: expected {:record ... :check ...} or {:init ... :tabu? ... :register ...}"
                         {:keys (keys tabu)})))

       :else
       (throw (ex-info "Invalid :tabu option: expected fn, map, or JAMES TabuMemory"
                       {:tabu tabu}))))))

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
             (let [d (double spec)]
               (when-not (Double/isFinite d)
                 (throw (ex-info "Duration must be a finite number" {:spec spec})))
               (* d 1000.0))

             (and (vector? spec) (= 2 (count spec)))
             (let [[n unit] spec
                   factor (get unit->nanos unit)]
               (when-not (and (number? n) (Double/isFinite (double n)))
                 (throw (ex-info "Duration value must be a finite number" {:spec spec})))
               (when-not factor
                 (throw (ex-info (str "Unknown time unit: " unit) {:spec spec :unit unit})))
               (/ (* (double n) (double factor)) 1e6))

             :else
             (throw (ex-info "Duration must be a number (seconds) or [number unit-kw]"
                             {:spec spec})))]
    (when (<= ms 0.0)
      (throw (ex-info "Duration must be > 0" {:spec spec})))
    (max 1 (Math/round (double ms)))))

(def ^:private valid-stop-keys
  #{:max-runtime :max-time-without-improvement
    :max-steps :max-steps-without-improvement
    :min-delta :target-score})

(defn validate-stop-map!
  "Validates a :stop map upfront, rejecting unknown keys, nil/false values,
   non-integer step counts, and non-finite bounds. Returns true if at least
   one active stop criterion is configured."
  [stop-map]
  (when (some? stop-map)
    (when-not (map? stop-map)
      (throw (ex-info ":stop must be a map" {:stop stop-map})))
    (doseq [[k v] stop-map]
      (when-not (valid-stop-keys k)
        (throw (ex-info (str "Unknown :stop criterion key: " k) {:key k :stop stop-map})))
      (when (or (nil? v) (false? v))
        (throw (ex-info (str "Stop criterion " k " must have a valid value, got " (pr-str v))
                        {:key k :value v})))
      (case k
        (:max-runtime :max-time-without-improvement)
        (parse-duration-ms v)

        (:max-steps :max-steps-without-improvement)
        (when-not (and (integer? v) (pos? v))
          (throw (ex-info (str k " must be a positive integer") {:key k :value v})))

        :min-delta
        (when-not (and (number? v) (Double/isFinite (double v)) (> (double v) 0.0))
          (throw (ex-info ":min-delta must be a finite number > 0" {:value v})))

        :target-score
        (when-not (and (number? v) (Double/isFinite (double v)))
          (throw (ex-info ":target-score must be a finite number" {:value v}))))))
  (boolean (seq stop-map)))

(defn attach-stop-criteria!
  "Attaches JAMES StopCriteria and fast listener short-circuits to `search`."
  [^Search search stop-map minimizing?]
  (when (validate-stop-map! stop-map)
    (let [{:keys [max-runtime max-time-without-improvement
                  max-steps max-steps-without-improvement
                  min-delta target-score]} stop-map]
      (when max-runtime
        (.addStopCriterion search (MaxRuntime. (parse-duration-ms max-runtime) TimeUnit/MILLISECONDS)))
      (when max-time-without-improvement
        (.addStopCriterion search (MaxTimeWithoutImprovement.
                                   (parse-duration-ms max-time-without-improvement)
                                   TimeUnit/MILLISECONDS)))
      (when max-steps
        (.addStopCriterion search (MaxSteps. (long max-steps))))
      (when max-steps-without-improvement
        (.addStopCriterion search (MaxStepsWithoutImprovement. (long max-steps-without-improvement))))
      (when min-delta
        (.addStopCriterion search (MinDelta. (double min-delta))))
      (when (some? target-score)
        (let [target (double target-score)
              hit? (if minimizing?
                     (fn [^double v] (<= v target))
                     (fn [^double v] (>= v target)))
              target-met? (fn [^Search s]
                            (boolean
                             (when-let [ev (.getBestSolutionEvaluation s)]
                               (let [val (.getBestSolutionValidation s)]
                                 (and (or (nil? val) (.passed val))
                                      (hit? (.getValue ev)))))))]
          (.addStopCriterion
           search
           (reify StopCriterion
             (searchShouldStop [_ s] (target-met? s))))
          ;; Immediate short-circuit on newBestSolution AND on searchStarted (handles
          ;; incoming solutions already meeting target in :piped stages!)
          (.addSearchListener
           search
           (reify SearchListener
             (searchStarted [_ s]
               (when (target-met? s)
                 (.stop s)))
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

(defn- safe-geo-mean ^double [^double a ^double b]
  ;; Overflow-free geometric mean using logs (handles 1e200 * 1e200 without Infinity)
  (let [gm (Math/exp (* 0.5 (+ (Math/log a) (Math/log b))))]
    (if (and (Double/isFinite gm) (> gm 0.0))
      gm
      a)))

(defn calibrate-temps
  "Samples random valid moves across initial solutions to estimate sensible
   {:min-temp ... :max-temp ... :temp ...} bounds for temperature-based strategies.
   Validates each initial solution before evaluating it."
  ([^Problem gp ^Neighbourhood j-neigh minimizing? fixed-init?]
   (calibrate-temps gp j-neigh minimizing? fixed-init? nil nil))
  ([^Problem gp ^Neighbourhood j-neigh minimizing? fixed-init? v-cancelled error-ctx]
   (let [rnd (ThreadLocalRandom/current)
         num-starts (if fixed-init? 1 5)
         samples-per-start (if fixed-init? 400 100)
         deltas (ArrayList.)]
     (loop [i 0]
       (when (and (< i num-starts)
                  (not (and v-cancelled @v-cancelled))
                  (not (and error-ctx (failed? error-ctx))))
         (let [^Solution cur (.createRandomSolution gp rnd)]
           (when-not (and error-ctx (failed? error-ctx))
             (let [cur-val (.validate gp cur)]
               (when (and (not (and error-ctx (failed? error-ctx)))
                          (.passed cur-val))
                 (let [cur-eval (.evaluate gp cur)
                       cur-v (.getValue cur-eval)]
                   (loop [j 0]
                     (when (and (< j samples-per-start)
                                (not (and v-cancelled @v-cancelled))
                                (not (and error-ctx (failed? error-ctx))))
                       (when-let [mv (.getRandomMove j-neigh cur rnd)]
                         (let [nv (.validate gp mv cur cur-val)]
                           (when (and (not (and error-ctx (failed? error-ctx)))
                                      (.passed nv))
                             (let [ne (.evaluate gp mv cur cur-eval)
                                   nv-score (.getValue ne)
                                   worsening (if minimizing?
                                               (- nv-score cur-v)
                                               (- cur-v nv-score))]
                               (when (and (Double/isFinite worsening) (> worsening 0.0))
                                 (.add deltas worsening))))))
                       (recur (inc j)))))))))
         (recur (inc i))))
     (if (.isEmpty deltas)
       {:min-temp 1e-4 :max-temp 1.0 :temp 0.01}
       (let [arr (double-array (.size deltas))]
         (dotimes [i (alength arr)]
           (aset arr i (double (.get deltas i))))
         (java.util.Arrays/sort arr)
         (let [cnt (alength arr)
               p75 (aget arr (min (dec cnt) (int (* 0.75 cnt))))
               p5  (aget arr (min (dec cnt) (int (* 0.05 cnt))))
               raw-max (/ (- p75) (Math/log 0.8))
               max-temp (if (Double/isFinite raw-max) (max 1e-6 raw-max) 1e300)
               raw-min (/ (- p5) (Math/log 0.01))
               min-temp (min (* 1e-3 max-temp)
                             (max 1e-9 (if (Double/isFinite raw-min) raw-min (* 1e-3 max-temp))))
               metro-temp (safe-geo-mean min-temp max-temp)]
           {:min-temp min-temp
            :max-temp max-temp
            :temp metro-temp}))))))

(defn- resolve-temp-bounds
  "Resolves {:min-temp :max-temp :calibrated?} preserving any explicitly supplied bound
   and rejecting invalid/reversed explicit ranges."
  [problem j-neigh minimizing? fixed-init? opts v-cancelled error-ctx strict-lt?]
  (let [exp-min (:min-temp opts)
        exp-max (:max-temp opts)]
    (when (some? exp-min)
      (when-not (and (number? exp-min) (Double/isFinite (double exp-min)) (> (double exp-min) 0.0))
        (throw (ex-info ":min-temp must be a finite number > 0" {:min-temp exp-min}))))
    (when (some? exp-max)
      (when-not (and (number? exp-max) (Double/isFinite (double exp-max)) (> (double exp-max) 0.0))
        (throw (ex-info ":max-temp must be a finite number > 0" {:max-temp exp-max}))))
    (cond
      (and (some? exp-min) (some? exp-max))
      (let [lo (double exp-min)
            hi (double exp-max)]
        (when (if strict-lt? (>= lo hi) (> lo hi))
          (throw (ex-info (if strict-lt?
                            ":min-temp must be strictly less than :max-temp"
                            ":min-temp must be <= :max-temp")
                          {:min-temp lo :max-temp hi})))
        {:min-temp lo :max-temp hi :calibrated? false})

      (some? exp-min)
      (let [lo (double exp-min)
            cal (calibrate-temps problem j-neigh minimizing? fixed-init? v-cancelled error-ctx)
            scaled (* 10.0 lo)
            hi (max (double (:max-temp cal)) (if (Double/isFinite scaled) scaled Double/MAX_VALUE))]
        {:min-temp lo :max-temp hi :calibrated? true})

      (some? exp-max)
      (let [hi (double exp-max)
            cal (calibrate-temps problem j-neigh minimizing? fixed-init? v-cancelled error-ctx)
            lo (min (double (:min-temp cal)) (* 1e-3 hi))]
        {:min-temp lo :max-temp hi :calibrated? true})

      :else
      (let [cal (calibrate-temps problem j-neigh minimizing? fixed-init? v-cancelled error-ctx)
            lo (double (:min-temp cal))
            hi (double (:max-temp cal))
            lo (if (and strict-lt? (>= lo hi)) (* 0.1 hi) lo)]
        {:min-temp lo :max-temp hi :calibrated? true}))))

;; ---------------------------------------------------------------------------
;; Search Strategy Validation & Construction
;; ---------------------------------------------------------------------------

(def ^:const non-terminating-strategies
  #{:random-descent :parallel-tempering :simulated-annealing
    :metropolis :tabu :vns :random-search})

(def ^:const supported-strategies
  #{:random-descent :steepest-descent :parallel-tempering
    :simulated-annealing :metropolis :tabu :vnd :vns
    :piped :random-search :exhaustive})

(defn- require-random-move! [strategy neigh]
  (when-not neigh
    (throw (ex-info (str "Strategy " strategy " requires :neighborhood") {:strategy strategy})))
  ;; Normalize upfront so malformed custom maps fail during validation rather than mid-search
  (let [norm (n/normalize-neighborhood neigh)]
    (when-not (n/has-random-move? norm)
      (throw (ex-info (str "Strategy " strategy " requires a neighborhood supporting :random-move (or :random-neighbor)")
                      {:strategy strategy})))))

(defn- require-all-moves! [strategy neigh]
  (when-not neigh
    (throw (ex-info (str "Strategy " strategy " requires :neighborhood") {:strategy strategy})))
  (let [norm (n/normalize-neighborhood neigh)]
    (when-not (n/has-all-moves? norm)
      (throw (ex-info (str "Strategy " strategy " requires a neighborhood supporting :all-moves (or :all-neighbors)")
                      {:strategy strategy})))))

(def ^:private unsupported-nested-piped-keys
  [:stop :on-start :on-best :on-step :on-stop :progress?])

(defn- flatten-piped-stages
  "Flattens nested :piped stages into a single flat sequence of stage maps,
   inheriting parent :neighborhood when omitted. Rejects group-level :stop or
   callbacks on nested :piped stages so they are never silently discarded."
  [stages parent-neigh]
  (mapcat (fn [st]
            (let [eff (merge (when parent-neigh {:neighborhood parent-neigh}) st)]
              (if (= :piped (:strategy eff))
                (do
                  (when-not (seq (:stages eff))
                    (throw (ex-info "Nested :piped stage requires non-empty :stages" {:stage eff})))
                  (when-let [bad-ks (seq (filter #(contains? st %) unsupported-nested-piped-keys))]
                    (throw (ex-info (str "Nested :piped stages do not support group-level "
                                         (vec bad-ks)
                                         "; place :stop and callbacks on leaf stages or the top-level :piped")
                                    {:unsupported-keys (vec bad-ks) :stage st})))
                  (flatten-piped-stages (:stages eff) (:neighborhood eff)))
                [eff])))
          stages))

(defn validate-opts!
  "Validates search options recursively on the calling thread before launching
   any sync or async search."
  [opts blocking?]
  (when-not (map? opts)
    (throw (ex-info "Search options must be a map" {:opts opts})))
  (let [strategy (or (:strategy opts) :random-descent)
        neigh (:neighborhood opts)
        stop-map (:stop opts)
        has-stop? (validate-stop-map! stop-map)
        has-runtime-stop? (boolean (:max-runtime stop-map))]
    (when-not (supported-strategies strategy)
      (throw (ex-info (str "Unknown :strategy " strategy)
                      {:strategy strategy :supported (vec supported-strategies)})))
    (when (and blocking?
               (contains? non-terminating-strategies strategy)
               (not has-stop?))
      (throw (ex-info (str "Blocking mr/optimize requires :stop for non-terminating strategy " strategy
                           " (or use mr/optimize-async to stop manually with mr/stop!)")
                      {:strategy strategy})))
    (case strategy
      :random-descent
      (require-random-move! strategy neigh)

      :steepest-descent
      (require-all-moves! strategy neigh)

      :metropolis
      (do
        (require-random-move! strategy neigh)
        (when (some? (:temp opts))
          (let [t (:temp opts)]
            (when-not (and (number? t) (Double/isFinite (double t)) (> (double t) 0.0))
              (throw (ex-info ":temp must be a finite number > 0" {:temp t}))))))

      :simulated-annealing
      (do
        (require-random-move! strategy neigh)
        (when (contains? opts :cooling)
          (let [c (:cooling opts)]
            (when-not (and (number? c) (Double/isFinite (double c)) (< 0.0 (double c) 1.0))
              (throw (ex-info ":cooling must be a finite number strictly in (0, 1)" {:cooling c})))))
        (when (some? (:min-temp opts))
          (let [lo (:min-temp opts)]
            (when-not (and (number? lo) (Double/isFinite (double lo)) (> (double lo) 0.0))
              (throw (ex-info ":min-temp must be a finite number > 0" {:min-temp lo})))))
        (when (some? (:max-temp opts))
          (let [hi (:max-temp opts)]
            (when-not (and (number? hi) (Double/isFinite (double hi)) (> (double hi) 0.0))
              (throw (ex-info ":max-temp must be a finite number > 0" {:max-temp hi})))))
        (when (and (some? (:min-temp opts)) (some? (:max-temp opts)))
          (when (> (double (:min-temp opts)) (double (:max-temp opts)))
            (throw (ex-info ":min-temp must be <= :max-temp"
                            {:min-temp (:min-temp opts) :max-temp (:max-temp opts)})))))

      :parallel-tempering
      (do
        (require-random-move! strategy neigh)
        (when (contains? opts :replicas)
          (let [r (:replicas opts)]
            (when-not (and (integer? r) (>= r 2))
              (throw (ex-info ":replicas must be an integer >= 2" {:replicas r})))))
        (when (contains? opts :replica-steps)
          (let [rs (:replica-steps opts)]
            (when-not (and (integer? rs) (pos? rs))
              (throw (ex-info ":replica-steps must be a positive integer" {:replica-steps rs})))))
        (when (some? (:min-temp opts))
          (let [lo (:min-temp opts)]
            (when-not (and (number? lo) (Double/isFinite (double lo)) (> (double lo) 0.0))
              (throw (ex-info ":min-temp must be a finite number > 0" {:min-temp lo})))))
        (when (some? (:max-temp opts))
          (let [hi (:max-temp opts)]
            (when-not (and (number? hi) (Double/isFinite (double hi)) (> (double hi) 0.0))
              (throw (ex-info ":max-temp must be a finite number > 0" {:max-temp hi})))))
        (when (and (some? (:min-temp opts)) (some? (:max-temp opts)))
          (when (>= (double (:min-temp opts)) (double (:max-temp opts)))
            (throw (ex-info ":min-temp must be strictly less than :max-temp for :parallel-tempering"
                            {:min-temp (:min-temp opts) :max-temp (:max-temp opts)})))))

      :tabu
      (do
        (require-all-moves! strategy neigh)
        (make-tenure-fn (:tabu-size opts))
        (when (fn? (:tabu opts))
          (classify-tabu-fn (:tabu opts))))

      :vnd
      (let [neighs (:neighborhoods opts)]
        (when-not (seq neighs)
          (throw (ex-info "Strategy :vnd requires a non-empty :neighborhoods vector" {:opts opts})))
        (doseq [nb neighs]
          (require-all-moves! :vnd nb)))

      :vns
      (let [shaking (:shaking opts)
            ls-opts (merge (when neigh {:neighborhood neigh})
                           (or (:local-search opts) {:strategy :steepest-descent}))
            ls-strat (or (:strategy ls-opts) :random-descent)]
        (when-not (seq shaking)
          (throw (ex-info "Strategy :vns requires a non-empty :shaking vector of neighborhoods"
                          {:opts opts})))
        (doseq [nb shaking]
          (require-random-move! :vns nb))
        (validate-opts! ls-opts (and blocking? (not has-runtime-stop?)))
        (when (#{:random-search :exhaustive} ls-strat)
          (throw (ex-info ":vns :local-search must be a local search strategy" {:local-search ls-opts}))))

      :piped
      (let [stages (:stages opts)]
        (when-not (seq stages)
          (throw (ex-info "Strategy :piped requires a non-empty :stages vector" {:opts opts})))
        (let [flat (flatten-piped-stages stages neigh)]
          (doseq [st flat]
            (let [st-strat (or (:strategy st) :random-descent)]
              (when (#{:random-search :exhaustive} st-strat)
                (throw (ex-info "Each stage in :piped must be a local search strategy" {:stage st})))
              (validate-opts! st (and blocking? (not has-runtime-stop?)))))))

      :random-search nil

      :exhaustive
      (when-not (contains? opts :solutions-seq)
        (throw (ex-info "Strategy :exhaustive requires :solutions-seq" {:opts opts}))))))

(defn- build-solution-iterator [solutions-seq error-ctx]
  (let [v-pending (volatile! solutions-seq)
        v-realized (volatile! nil)
        v-has-realized (volatile! false)]
    (reify SolutionIterator
      (hasNext [_]
        (if (and error-ctx (failed? error-ctx))
          false
          (try
            (when-not @v-has-realized
              (vreset! v-realized (seq @v-pending))
              (vreset! v-has-realized true))
            (boolean @v-realized)
            (catch Throwable t
              (if error-ctx
                (do (record-error! error-ctx t) false)
                (throw t))))))
      (next [_]
        (let [s (if @v-has-realized @v-realized (seq @v-pending))]
          (when-not s
            (throw (java.util.NoSuchElementException. "No more solutions in :solutions-seq")))
          (let [elem (first s)]
            (vreset! v-pending (rest s))
            (vreset! v-realized nil)
            (vreset! v-has-realized false)
            (Solution. elem)))))))

(declare build-search)

(defn build-search
  "Constructs a JAMES Search for `problem-bundle` and `opts`.
   Returns {:search Search, :calibrated-temps ... (optional), :built-stages ... (optional)}."
  ([problem-bundle fixed-init? opts]
   (build-search problem-bundle fixed-init? opts nil nil nil))
  ([{:keys [^Problem problem minimizing?] :as problem-bundle}
    fixed-init? opts error-ctx v-cancelled attach-stages-fn]
   (let [strategy (or (:strategy opts) :random-descent)
         neigh (:neighborhood opts)
         sname (or (:name opts) (name strategy))]
     (case strategy
       :random-descent
       {:search (RandomDescent. sname problem (build-neighborhood neigh error-ctx))}

       :steepest-descent
       {:search (SafeSteepestDescent. sname problem (build-neighborhood neigh error-ctx))}

       :metropolis
       (let [j-neigh (build-neighborhood neigh error-ctx)
             explicit-temp (:temp opts)
             cal (when (nil? explicit-temp)
                   (calibrate-temps problem j-neigh minimizing? fixed-init? v-cancelled error-ctx))
             temp (double (or explicit-temp (:temp cal)))]
         (cond-> {:search (MetropolisSearch. sname problem j-neigh temp)}
           cal (assoc :calibrated-temps {:temp temp})))

       :simulated-annealing
       (let [j-neigh (build-neighborhood neigh error-ctx)
             {:keys [min-temp max-temp calibrated?]}
             (resolve-temp-bounds problem j-neigh minimizing? fixed-init? opts v-cancelled error-ctx false)
             stop-map (:stop opts)
             max-steps (long (or (:max-steps stop-map) 0))
             max-rt-ms (long (if-let [rt (:max-runtime stop-map)]
                               (parse-duration-ms rt)
                               0))
             cooling (double (or (:cooling opts) 0.0))]
         (cond-> {:search (SimulatedAnnealing. sname problem j-neigh
                                               min-temp max-temp max-steps max-rt-ms cooling)}
           calibrated? (assoc :calibrated-temps {:min-temp min-temp :max-temp max-temp})))

       :parallel-tempering
       (let [j-neigh (build-neighborhood neigh error-ctx)
             replicas (int (or (:replicas opts) 8))
             {:keys [min-temp max-temp calibrated?]}
             (resolve-temp-bounds problem j-neigh minimizing? fixed-init? opts v-cancelled error-ctx true)
             frame (when error-ctx (:binding-frame error-ctx))
             replica-wrapper
             (reify Consumer
               (accept [_ r]
                 (let [prev-flag (.get in-search-thread?)
                       prev-frame (when frame (Var/getThreadBindingFrame))]
                   (.set in-search-thread? Boolean/TRUE)
                   (when frame
                     (Var/resetThreadBindingFrame frame))
                   (try
                     (.run ^Runnable r)
                     (finally
                       (when frame
                         (Var/resetThreadBindingFrame prev-frame))
                       (.set in-search-thread? prev-flag))))))
             pt (SafeParallelTempering. sname problem j-neigh replicas min-temp max-temp replica-wrapper)]
         (when-let [rs (:replica-steps opts)]
           (.setReplicaSteps pt (long rs)))
         (cond-> {:search pt}
           calibrated? (assoc :calibrated-temps {:min-temp min-temp :max-temp max-temp})))

       :tabu
       (let [j-neigh (build-neighborhood neigh error-ctx)
             tmem (build-tabu-memory opts error-ctx)
             search (if (:first-improvement? opts)
                      (FirstImprovementTabuSearch. sname problem j-neigh tmem)
                      (SafeTabuSearch. sname problem j-neigh tmem))]
         {:search search})

       :vnd
       (let [j-neighs (ArrayList. ^Collection (mapv #(build-neighborhood % error-ctx)
                                                    (:neighborhoods opts)))]
         {:search (SafeVariableNeighbourhoodDescent. sname problem j-neighs)})

       :vns
       (let [j-shaking (ArrayList. ^Collection (mapv #(build-neighborhood % error-ctx)
                                                     (:shaking opts)))
             raw-ls (merge (when neigh {:neighborhood neigh})
                           (or (:local-search opts) {:strategy :steepest-descent}))
             pre-cal-one
             (fn [ls-map]
               (let [ls-strat (or (:strategy ls-map) :random-descent)]
                 (cond
                   (= ls-strat :piped)
                   (let [flat (flatten-piped-stages (:stages ls-map) (:neighborhood ls-map))
                         resolved (mapv (fn [st]
                                          (let [s-strat (or (:strategy st) :random-descent)
                                                cal (when (and (#{:metropolis :simulated-annealing :parallel-tempering} s-strat)
                                                               (or (and (= s-strat :metropolis) (nil? (:temp st)))
                                                                   (and (#{:simulated-annealing :parallel-tempering} s-strat)
                                                                        (or (nil? (:min-temp st)) (nil? (:max-temp st))))))
                                                      (let [jnb (build-neighborhood (:neighborhood st) error-ctx)]
                                                        (if (= s-strat :metropolis)
                                                          {:temp (:temp (calibrate-temps problem jnb minimizing? fixed-init? v-cancelled error-ctx))}
                                                          (select-keys (resolve-temp-bounds problem jnb minimizing? fixed-init?
                                                                                            st v-cancelled error-ctx (= s-strat :parallel-tempering))
                                                                       [:min-temp :max-temp]))))]
                                            [(merge st cal) cal]))
                                        flat)
                         cals (keep second resolved)]
                     {:opts (assoc ls-map :stages (mapv first resolved))
                      :cal  (when (seq cals) (vec cals))})

                   (and (#{:metropolis :simulated-annealing :parallel-tempering} ls-strat)
                        (or (and (= ls-strat :metropolis) (nil? (:temp ls-map)))
                            (and (#{:simulated-annealing :parallel-tempering} ls-strat)
                                 (or (nil? (:min-temp ls-map)) (nil? (:max-temp ls-map))))))
                   (let [ls-jneigh (build-neighborhood (:neighborhood ls-map) error-ctx)
                         cal (if (= ls-strat :metropolis)
                               {:temp (:temp (calibrate-temps problem ls-jneigh minimizing? fixed-init? v-cancelled error-ctx))}
                               (select-keys (resolve-temp-bounds problem ls-jneigh minimizing? fixed-init?
                                                                 ls-map v-cancelled error-ctx (= ls-strat :parallel-tempering))
                                            [:min-temp :max-temp]))]
                     {:opts (merge ls-map cal)
                      :cal  cal})

                   :else
                   {:opts ls-map :cal nil})))
             {:keys [opts cal]} (pre-cal-one raw-ls)
             eff-ls-opts opts
             factory (reify LocalSearchFactory
                       (create [_ _p]
                         (if (and error-ctx (failed? error-ctx))
                           nil
                           (try
                             (let [{:keys [search built-stages]}
                                   (build-search problem-bundle fixed-init? eff-ls-opts
                                                 error-ctx v-cancelled attach-stages-fn)]
                               (attach-stop-criteria! search (:stop eff-ls-opts) minimizing?)
                               (when attach-stages-fn
                                 (if built-stages
                                   (attach-stages-fn search built-stages)
                                   (attach-stages-fn nil [{:search search :opts eff-ls-opts}])))
                               ^LocalSearch search)
                             (catch Throwable t
                               (if error-ctx
                                 (do (record-error! error-ctx t) nil)
                                 (throw t)))))))]
         (cond-> {:search (SafeVariableNeighbourhoodSearch. sname problem j-shaking factory)}
           cal (assoc :calibrated-temps cal)))

       :piped
       (let [flat-stages (flatten-piped-stages (:stages opts) neigh)
             built-stages (mapv (fn [eff]
                                  (let [res (build-search problem-bundle fixed-init? eff
                                                          error-ctx v-cancelled attach-stages-fn)
                                        ^Search s (:search res)]
                                    (attach-stop-criteria! s (:stop eff) minimizing?)
                                    (assoc res :opts eff)))
                                flat-stages)
             j-stages (ArrayList. ^Collection (mapv :search built-stages))
             cals (keep :calibrated-temps built-stages)]
         (cond-> {:search (PipedLocalSearch. sname problem j-stages)
                  :built-stages built-stages}
           (seq cals) (assoc :calibrated-temps (vec cals))))

       :random-search
       {:search (RandomSearch. sname problem)}

       :exhaustive
       {:search (ExhaustiveSearch. sname problem (build-solution-iterator (:solutions-seq opts) error-ctx))}))))

;; ---------------------------------------------------------------------------
;; Snapshot extraction
;; ---------------------------------------------------------------------------

(def ^:private ^:const max-plausible-runtime-ms 86400000000) ;; ~1000 days (guards against uninitialized startTime=-1)

(defn live-stats
  "Reads live counters from a JAMES Search safely (clamping negative pre-start
   values and uninitialized epoch-minus-(-1) runtimes to 0)."
  [^Search search]
  (if (nil? search)
    {:runtime-ms 0 :time-since-improvement-ms 0 :steps 0}
    (let [raw-rt (.getRuntime search)
          rt (if (or (< raw-rt 0) (> raw-rt max-plausible-runtime-ms)) 0 raw-rt)
          raw-twi (.getTimeWithoutImprovement search)
          twi (if (or (< raw-twi 0) (> raw-twi max-plausible-runtime-ms)) 0 raw-twi)
          steps (max 0 (.getSteps search))
          base {:runtime-ms rt
                :time-since-improvement-ms twi
                :steps steps}]
      (if (instance? NeighbourhoodSearch search)
        (assoc base
               :accepted-moves (max 0 (.getNumAcceptedMoves ^NeighbourhoodSearch search))
               :rejected-moves (max 0 (.getNumRejectedMoves ^NeighbourhoodSearch search)))
        base))))

(defn status->kw [^SearchStatus st]
  (condp = st
    SearchStatus/IDLE :idle
    SearchStatus/INITIALIZING :initializing
    SearchStatus/RUNNING :running
    SearchStatus/TERMINATING :terminating
    SearchStatus/DISPOSED :disposed
    :unknown))
