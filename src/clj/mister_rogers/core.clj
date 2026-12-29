(ns mister-rogers.core
  "Declarative local neighborhood search for Clojure, built on JAMES."
  (:refer-clojure :exclude [await])
  (:require [mister-rogers.james :as james])
  (:import [clojure.lang IDeref IRef Var]
           [io.github.engelberg.mister_rogers Solution]
           [java.io Closeable]
           [java.math BigDecimal]
           [java.util Date]
           [org.jamesframework.core.search Search]
           [org.jamesframework.core.search.listeners SearchListener]
           [org.jamesframework.core.search.status SearchStatus]))

;; ---------------------------------------------------------------------------
;; Callback-thread marker (uses shared james/in-search-thread? ThreadLocal)
;; ---------------------------------------------------------------------------

(defn- with-callback-flag [f]
  (let [prev (.get james/in-search-thread?)]
    (.set james/in-search-thread? Boolean/TRUE)
    (try
      (f)
      (finally
        (.set james/in-search-thread? prev)))))

;; ---------------------------------------------------------------------------
;; State assembly & listener wiring
;; ---------------------------------------------------------------------------

(defn- build-snapshot
  [base-state v-search]
  (let [s (when v-search @v-search)
        live (if (and s (= (:status base-state) :running))
               (james/live-stats s)
               {})]
    (cond-> (merge base-state live)
      ;; Keep :steps monotonic so deref inside an improvement watch matches (:steps new-v)
      (and (some? (:steps base-state)) (some? (:steps live)))
      (assoc :steps (max (long (:steps base-state)) (long (:steps live)))))))

(defn- safe-invoke-callback! [error-ctx f arg]
  (when f
    (try
      (with-callback-flag #(f arg))
      (catch Throwable t
        (if error-ctx
          (james/record-error! error-ctx t)
          (throw t))))))

(defn- safe-swap!
  "Swaps state-atom while marking in-callback? true for watches and capturing
   any watch exception into error-ctx so JAMES can still exit and dispose cleanly."
  [state-atom error-ctx f]
  (try
    (with-callback-flag #(swap! state-atom f))
    (catch Throwable t
      (when error-ctx
        (james/record-error! error-ctx t))
      @state-atom)))

(defn- attach-listeners!
  [^Search search state-atom {:keys [minimizing? soft-entries]}
   {:keys [history? progress? on-start on-best on-step on-stop]
    :or {history? true}}
   {:keys [error-ctx v-cancelled ^Search parent-search stage?]}]
  (let [v-last-imp-ms (volatile! 0)
        v-running-entered (volatile! false)
        v-started-fired (volatile! false)
        parent-terminated? (fn []
                             (and parent-search
                                  (let [pst (.getStatus parent-search)]
                                    (or (= pst SearchStatus/TERMINATING)
                                        (= pst SearchStatus/IDLE)
                                        (= pst SearchStatus/DISPOSED)))))]
    (.addSearchListener
     search
     (reify SearchListener
       (statusChanged [_ _s new-status]
         (when (= new-status SearchStatus/RUNNING)
           (vreset! v-running-entered true)))
       (searchStarted [_ s]
         (vreset! v-last-imp-ms 0)
         (vreset! v-running-entered false)
         (cond
           (and v-cancelled @v-cancelled)
           (.stop s)

           (and stage? (parent-terminated?))
           (.stop s)

           :else
           (do
             (vreset! v-started-fired true)
             ;; For stages seeded before searchStarted, hydrate state-atom from the
             ;; incoming feasible best so :on-step/:on-stop report it even without improvement.
             (when stage?
               (when-let [^Solution inc-sol (.getBestSolution s)]
                 (when-let [inc-ev (.getBestSolutionEvaluation s)]
                   (let [inc-val (.getBestSolutionValidation s)]
                     (when (or (nil? inc-val) (.passed inc-val))
                       (let [{:keys [score evaluation penalties]}
                             (james/extract-score-and-penalties inc-ev minimizing? soft-entries)]
                         (swap! state-atom
                                (fn [st]
                                  (cond-> (assoc st
                                                 :solution (.-o inc-sol)
                                                 :score score
                                                 :evaluation evaluation)
                                    (some? penalties) (assoc :penalties penalties))))))))))
             (safe-invoke-callback! error-ctx on-start
                                    (merge @state-atom (james/live-stats s))))))
       (newBestSolution [_ s sol eval _val]
         (when (and (not (and error-ctx @(:v-error error-ctx)))
                    (not (and stage? (not @v-started-fired)))
                    (not (and stage? (parent-terminated?))))
           (let [in-step? (boolean @v-running-entered)
                 stats (james/live-stats s)
                 now-ms (if in-step? (long (:runtime-ms stats)) 0)
                 prev-ms (long @v-last-imp-ms)
                 delta-ms (if in-step? (max 0 (- now-ms prev-ms)) 0)
                 _ (vreset! v-last-imp-ms now-ms)
                 step (if in-step? (inc (long (:steps stats))) 0)
                 sol-val (.-o ^Solution sol)
                 {:keys [score evaluation penalties]}
                 (try
                   (james/extract-score-and-penalties eval minimizing? soft-entries)
                   (catch Throwable t
                     (when error-ctx (james/record-error! error-ctx t))
                     {:score nil :evaluation nil}))
                 entry (cond-> {:solution sol-val
                                :score score
                                :runtime-ms now-ms
                                :delta-ms delta-ms
                                :step step
                                :timestamp (Date.)}
                         (some? penalties) (assoc :penalties penalties))]
             (when-not (and error-ctx @(:v-error error-ctx))
               (safe-swap!
                state-atom error-ctx
                (fn [st]
                  (cond-> (-> st
                              (merge (assoc stats :runtime-ms now-ms :steps step))
                              (assoc :solution sol-val
                                     :score score
                                     :evaluation evaluation))
                    (some? penalties) (assoc :penalties penalties)
                    history? (update :history conj entry))))
               (when (and progress? (not (and error-ctx @(:v-error error-ctx))))
                 (safe-invoke-callback!
                  error-ctx
                  (fn [_]
                    (println (format "[t=%6.2fs | step=%d] new best score: %s"
                                     (/ (double now-ms) 1000.0) step (pr-str score)))
                    (flush))
                  nil))
               (when-not (and error-ctx @(:v-error error-ctx))
                 (safe-invoke-callback! error-ctx on-best entry))))))
       (stepCompleted [_ s _num-steps]
         (when (and on-step (not (and error-ctx @(:v-error error-ctx))))
           (safe-invoke-callback! error-ctx on-step
                                  (merge @state-atom (james/live-stats s)))))
       (searchStopped [_ s]
         (when-not (and stage? (not @v-started-fired))
           ;; Compute candidate final state locally, run :on-stop BEFORE publishing
           ;; the single terminal state so watches never see two terminal statuses
           ;; (e.g. :done followed by :error if :on-stop throws).
           (let [pre-err (when error-ctx @(:v-error error-ctx))
                 stopped? (boolean (and v-cancelled @v-cancelled))
                 pre-status (cond
                              pre-err :error
                              stopped? :stopped
                              :else :done)
                 final-stats (james/live-stats s)
                 candidate (cond-> (-> @state-atom
                                       (merge final-stats)
                                       (assoc :status pre-status))
                             pre-err (assoc :error pre-err))]
             (when (and on-stop (nil? pre-err))
               (safe-invoke-callback! error-ctx on-stop candidate))
             (let [post-err (when error-ctx @(:v-error error-ctx))
                   final-status (cond
                                  post-err :error
                                  stopped? :stopped
                                  :else :done)]
               (try
                 (with-callback-flag
                  #(swap! state-atom
                          (fn [st]
                            (cond-> (-> st
                                        (merge final-stats)
                                        (assoc :status final-status))
                              post-err (assoc :error post-err)))))
                 (catch Throwable _
                   ;; Terminal state is already installed in state-atom; don't abort cleanup.
                   nil))))))))))

(defn- make-stage-attacher [problem-bundle error-ctx v-cancelled]
  (fn [^Search parent-search built-stages]
    (doseq [{:keys [^Search search opts]} built-stages]
      (let [{:keys [progress? on-start on-best on-step on-stop]} opts]
        (when (or progress? on-start on-best on-step on-stop)
          (let [stage-atom (atom {:status :running :solution nil :score nil})]
            (attach-listeners! search stage-atom problem-bundle
                               (assoc opts :history? false)
                               {:error-ctx error-ctx
                                :v-cancelled v-cancelled
                                :parent-search parent-search
                                :stage? true})))))))

;; ---------------------------------------------------------------------------
;; SearchRun handle (IDeref + IRef + Closeable)
;; ---------------------------------------------------------------------------

(declare stop!)

(deftype SearchRun [v-search state-atom done-promise lifecycle-lock
                    v-cancelled v-started v-worker-thread]
  IDeref
  (deref [_]
    (build-snapshot @state-atom v-search))

  IRef
  (setValidator [_ _vf]
    (throw (UnsupportedOperationException.
            "SearchRun is a read-only handle and does not support set-validator!")))
  (getValidator [_] nil)
  (getWatches [_] (.getWatches ^IRef state-atom))
  (addWatch [this k f]
    (.addWatch ^IRef state-atom k
               (fn [wk _ old-v new-v]
                 (with-callback-flag #(f wk this old-v new-v))))
    this)
  (removeWatch [this k]
    (.removeWatch ^IRef state-atom k)
    this)

  Closeable
  (close [this]
    (stop! this)))

(defn- initial-state-map [calibrated-temps history?]
  (cond-> {:status :running
           :solution nil
           :score nil
           :runtime-ms 0
           :time-since-improvement-ms 0
           :steps 0}
    history? (assoc :history [])
    (some? calibrated-temps) (assoc :calibrated-temps calibrated-temps)))

(defn- ensure-finalized!
  "Ensures terminal status is published if searchStopped did not run (e.g.
   cancelled before start or calibration/startup error), without firing
   duplicate watch notifications when already finalized."
  [state-atom v-search stopped-manually? err]
  (let [cur @state-atom]
    (when (or (= (:status cur) :running)
              (and err (nil? (:error cur))))
      (let [final-status (cond
                           err :error
                           stopped-manually? :stopped
                           :else :done)
            s (when v-search @v-search)
            final-stats (james/live-stats s)]
        (try
          (with-callback-flag
           #(swap! state-atom
                   (fn [st]
                     (if (= (:status st) :running)
                       (cond-> (-> st
                                   (merge final-stats)
                                   (assoc :status final-status))
                         err (assoc :error err))
                       (if (and err (nil? (:error st)))
                         (assoc st :status :error :error err)
                         st)))))
          (catch Throwable _ nil))))))

;; ---------------------------------------------------------------------------
;; Public API
;; ---------------------------------------------------------------------------

(defn optimize
  "Runs a local neighborhood search synchronously until a stop criterion is met
   (or a naturally terminating strategy like :steepest-descent, :vnd, or :exhaustive
   finishes), disposes all JAMES resources, and returns the final result map.

   `problem` is a map with required keys :goal (:minimize or :maximize),
   :init (0-arity fn or fixed starting solution), and :score (1-arity fn),
   plus optional :score-delta, :hard-constraints, and :soft-constraints.

   `opts` configures :strategy (default :random-descent), :neighborhood (or
   :neighborhoods / :shaking / :stages), :stop, :history? (default true),
   and optional callbacks (:progress?, :on-start, :on-best, :on-step, :on-stop)."
  [problem opts]
  (james/validate-problem! problem)
  (james/validate-opts! opts true)
  (let [fixed-init? (not (fn? (:init problem)))
        error-ctx (james/make-error-ctx)
        problem-bundle (james/build-problem problem error-ctx)
        attach-stages (make-stage-attacher problem-bundle error-ctx nil)
        {:keys [^Search search calibrated-temps built-stages]}
        (james/build-search problem-bundle fixed-init? opts error-ctx nil attach-stages)
        _ (vreset! (:v-search error-ctx) search)
        history? (get opts :history? true)
        state-atom (atom (initial-state-map calibrated-temps history?))
        prev-flag (.get james/in-search-thread?)]
    (.set james/in-search-thread? Boolean/TRUE)
    (try
      ;; If calibration or construction recorded an error, fail immediately without starting!
      (when-let [^Throwable cal-err @(:v-error error-ctx)]
        (throw cal-err))
      (james/attach-stop-criteria! search (:stop opts) (:minimizing? problem-bundle))
      (attach-listeners! search state-atom problem-bundle opts {:error-ctx error-ctx})
      (when built-stages
        (attach-stages search built-stages))
      (.start search)
      (finally
        (.set james/in-search-thread? prev-flag)
        (try (.dispose search) (catch Throwable _))))
    (when-let [^Throwable err @(:v-error error-ctx)]
      (throw err))
    (ensure-finalized! state-atom (:v-search error-ctx) false nil)
    @state-atom))

(defn optimize-async
  "Starts a local neighborhood search on a background daemon thread and
   immediately returns a non-blocking SearchRun handle implementing IDeref,
   IRef (supports add-watch / remove-watch), and java.io.Closeable.

   Validation happens synchronously on the calling thread; temperature calibration
   and search execution run on the background worker thread so this returns
   immediately. Deref `@run` at any time for a live snapshot. Call `(stop! run)`
   to stop early and dispose resources, or `(await run)` to block until completion.
   Omitting `:stop` is permitted."
  [problem opts]
  (james/validate-problem! problem)
  (james/validate-opts! opts false)
  (let [fixed-init? (not (fn? (:init problem)))
        history? (get opts :history? true)
        error-ctx (james/make-error-ctx)
        v-search (:v-search error-ctx)
        state-atom (atom (initial-state-map nil history?))
        done-promise (promise)
        lifecycle-lock (Object.)
        v-cancelled (volatile! false)
        v-started (volatile! false)
        v-worker-thread (volatile! nil)
        run (SearchRun. v-search state-atom done-promise lifecycle-lock
                        v-cancelled v-started v-worker-thread)]
    (let [caller-frame (:binding-frame error-ctx)
          worker
          (Thread.
           (fn []
             (let [prev-frame (when caller-frame (Var/getThreadBindingFrame))
                   prev-flag (.get james/in-search-thread?)]
               (when caller-frame
                 (Var/resetThreadBindingFrame caller-frame))
               (.set james/in-search-thread? Boolean/TRUE)
               (try
                 (vreset! v-worker-thread (Thread/currentThread))
                 (try
                   (when-not @v-cancelled
                     (let [problem-bundle (james/build-problem problem error-ctx)
                           attach-stages (make-stage-attacher problem-bundle error-ctx v-cancelled)
                           {:keys [^Search search calibrated-temps built-stages]}
                           (james/build-search problem-bundle fixed-init? opts error-ctx v-cancelled attach-stages)]
                       (locking lifecycle-lock
                         (vreset! v-search search))
                       (when calibrated-temps
                         (safe-swap! state-atom error-ctx #(assoc % :calibrated-temps calibrated-temps)))
                       ;; Never start the search if calibration or construction failed!
                       (when (and (not @v-cancelled) (nil? @(:v-error error-ctx)))
                         (locking lifecycle-lock
                           (when-not @v-cancelled
                             (vreset! v-started true)))
                         (when @v-started
                           (james/attach-stop-criteria! search (:stop opts) (:minimizing? problem-bundle))
                           (attach-listeners! search state-atom problem-bundle opts
                                              {:error-ctx error-ctx :v-cancelled v-cancelled})
                           (when built-stages
                             (attach-stages search built-stages))
                           (.start search)))))
                   (catch Throwable t
                     (james/record-error! error-ctx t))
                   (finally
                     (try
                       (when-let [^Search s @v-search]
                         (try (.dispose s) (catch Throwable _)))
                       (finally
                         (ensure-finalized! state-atom v-search (boolean @v-cancelled) @(:v-error error-ctx))
                         (deliver done-promise @state-atom)))))
                 (finally
                   (.set james/in-search-thread? prev-flag)
                   (when caller-frame
                     (Var/resetThreadBindingFrame prev-frame))))))
           (str "mister-rogers-" (or (:name opts) (name (or (:strategy opts) :random-descent)))))]
      (.setDaemon worker true)
      (.start worker))
    run))

(defn stop!
  "Cooperatively stops an async SearchRun, waits for clean resource disposal,
   and returns the final result map. If called from inside the worker thread
   or any search callback/watch/evaluation (including Parallel Tempering replica
   threads), signals stop non-blockingly and returns the current snapshot."
  [^SearchRun run]
  (let [lock (.-lifecycle-lock run)
        v-search (.-v-search run)]
    (locking lock
      (vreset! (.-v-cancelled run) true)
      (when-let [^Search s @v-search]
        (when @(.-v-started run)
          (.stop s)))))
  (if (or (identical? (Thread/currentThread) @(.-v-worker-thread run))
          (true? (.get james/in-search-thread?)))
    @run
    @(.-done-promise run)))

(defn await
  "Blocks until an async SearchRun finishes (via stop criteria or `stop!`)
   and returns the final result map. Optionally accepts timeout-ms and timeout-val."
  ([^SearchRun run]
   @(.-done-promise run))
  ([^SearchRun run timeout-ms timeout-val]
   (deref (.-done-promise run) timeout-ms timeout-val)))

(defn- safe-mean
  "Computes an overflow-safe arithmetic mean of finite numbers via Welford's
   online update (stays within [min, max] even for 3+ copies of Double/MAX_VALUE)."
  [nums]
  (let [[_ ^double m]
        (reduce (fn [[^long k ^double mean] x]
                  (let [k' (inc k)
                        dx (double x)]
                    [k' (+ mean (/ (- dx mean) (double k')))]))
                [0 0.0]
                nums)]
    m))

(defn- exact-lt? [a b]
  (if (or (and (instance? BigDecimal a) (ratio? b))
          (and (ratio? a) (instance? BigDecimal b)))
    (< (rationalize a) (rationalize b))
    (< a b)))

(defn- exact-gt? [a b]
  (if (or (and (instance? BigDecimal a) (ratio? b))
          (and (ratio? a) (instance? BigDecimal b)))
    (> (rationalize a) (rationalize b))
    (> a b)))

(defn compare-strategies
  "Benchmarks multiple strategies (and/or neighborhoods) on `problem`.
   `opts` takes:
   - `:strategies` — map of `{label strategy-opts}` (required)
   - `:runs` — positive integer number of runs per strategy (default 1)
   - any shared defaults (e.g. `:neighborhood`, `:stop`, `:history?`) merged into
     each strategy's opts map (individual entries in `:strategies` override defaults).

   Returns a map of `{label {:best-score ... :mean-score ... :best-solution ... :runs [...]}}`
   where `:mean-score` averages over feasible runs."
  [problem {:keys [strategies runs] :or {runs 1} :as opts}]
  (when-not (and (map? strategies) (seq strategies))
    (throw (ex-info "compare-strategies requires a non-empty :strategies map" {:opts opts})))
  (when-not (and (integer? runs) (pos? runs))
    (throw (ex-info "compare-strategies :runs must be a positive integer" {:runs runs})))
  (let [shared (dissoc opts :strategies :runs)
        minimizing? (= (:goal problem) :minimize)
        better? (if minimizing? exact-lt? exact-gt?)]
    (into {}
          (map (fn [[label strat-opts]]
                 (let [merged (merge shared strat-opts)
                       results (mapv (fn [_] (optimize problem merged)) (range runs))
                       valid-runs (filter #(some? (:score %)) results)
                       scores (map :score valid-runs)
                       best-run (when (seq valid-runs)
                                  (reduce (fn [a b] (if (better? (:score b) (:score a)) b a))
                                          valid-runs))
                       mean-score (when (seq scores)
                                    (safe-mean scores))]
                   [label {:best-score (:score best-run)
                           :mean-score mean-score
                           :best-solution (:solution best-run)
                           :runs results}])))
          strategies)))
