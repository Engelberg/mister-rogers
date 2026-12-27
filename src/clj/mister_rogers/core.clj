(ns mister-rogers.core
  "Declarative local neighborhood search for Clojure, built on JAMES."
  (:refer-clojure :exclude [await])
  (:require [mister-rogers.james :as james])
  (:import [clojure.lang IDeref IRef]
           [io.github.engelberg.mister_rogers Solution]
           [java.io Closeable]
           [java.util Date]
           [org.jamesframework.core.search Search]
           [org.jamesframework.core.search.listeners SearchListener]))

;; ---------------------------------------------------------------------------
;; Validation helpers
;; ---------------------------------------------------------------------------

(defn- validate-blocking-stop! [opts]
  (let [strategy (or (:strategy opts) :random-descent)
        stop-map (:stop opts)]
    (cond
      (= strategy :piped)
      (when (empty? stop-map)
        (doseq [stage (:stages opts)]
          (let [st-strat (or (:strategy stage) :random-descent)]
            (when (and (contains? james/non-terminating-strategies st-strat)
                       (empty? (:stop stage)))
              (throw (ex-info (str "Blocking mr/optimize requires :stop on non-terminating :piped stage " st-strat)
                              {:stage stage}))))))

      (and (contains? james/non-terminating-strategies strategy)
           (empty? stop-map))
      (throw (ex-info (str "Blocking mr/optimize requires :stop for non-terminating strategy " strategy
                           " (or use mr/optimize-async to stop manually with mr/stop!)")
                      {:strategy strategy})))))

;; ---------------------------------------------------------------------------
;; State assembly & listener wiring
;; ---------------------------------------------------------------------------

(defn- build-snapshot
  [base-state ^Search search]
  (let [live (if (= (:status base-state) :running)
               (james/live-stats search)
               {})]
    (merge base-state live)))

(defn- attach-listeners!
  [^Search search state-atom {:keys [minimizing? soft-entries]}
   {:keys [history? progress? on-start on-best on-step on-stop]
    :or {history? true}}]
  (let [v-last-imp-ms (volatile! 0)]
    (.addSearchListener
     search
     (reify SearchListener
       (searchStarted [_ s]
         (vreset! v-last-imp-ms 0)
         (when on-start
           (on-start (build-snapshot @state-atom s))))
       (newBestSolution [_ s sol eval _val]
         (let [now-ms (max 0 (.getRuntime s))
               prev-ms (long @v-last-imp-ms)
               delta-ms (max 0 (- now-ms prev-ms))
               _ (vreset! v-last-imp-ms now-ms)
               step (max 0 (.getSteps s))
               sol-val (.-o ^Solution sol)
               {:keys [score evaluation penalties]}
               (james/extract-score-and-penalties eval minimizing? soft-entries)
               entry (cond-> {:solution sol-val
                              :score score
                              :runtime-ms now-ms
                              :delta-ms delta-ms
                              :step step
                              :timestamp (Date.)}
                       (some? penalties) (assoc :penalties penalties))]
           (swap! state-atom
                  (fn [st]
                    (cond-> (assoc st
                                   :solution sol-val
                                   :score score
                                   :evaluation evaluation)
                      (some? penalties) (assoc :penalties penalties)
                      history? (update :history conj entry))))
           (when progress?
             (println (format "[t=%6.2fs | step=%d] new best score: %s"
                              (/ (double now-ms) 1000.0) step (pr-str score)))
             (flush))
           (when on-best
             (on-best entry))))
       (stepCompleted [_ s _num-steps]
         (when on-step
           (on-step (build-snapshot @state-atom s))))
       (searchStopped [_ s]
         (let [final-stats (james/live-stats s)]
           (swap! state-atom merge final-stats)
           (when on-stop
             (on-stop @state-atom))))))))

(defn- attach-stage-callbacks! [built-stages problem-bundle]
  (doseq [{:keys [^Search search opts]} built-stages]
    (let [{:keys [progress? on-start on-best on-step on-stop]} opts]
      (when (or progress? on-start on-best on-step on-stop)
        (let [stage-atom (atom {:status :running :solution nil :score nil :history []})]
          (attach-listeners! search stage-atom problem-bundle
                             (assoc opts :history? false)))))))

;; ---------------------------------------------------------------------------
;; SearchRun handle (IDeref + IRef + Closeable)
;; ---------------------------------------------------------------------------

(declare stop!)

(deftype SearchRun [^Search search state-atom done-promise lifecycle-lock v-cancelled v-started]
  IDeref
  (deref [_]
    (build-snapshot @state-atom search))

  IRef
  (setValidator [_ vf] (.setValidator ^IRef state-atom vf))
  (getValidator [_] (.getValidator ^IRef state-atom))
  (getWatches [_] (.getWatches ^IRef state-atom))
  (addWatch [this k f]
    (.addWatch ^IRef state-atom k
               (fn [wk _ old-v new-v]
                 (f wk this old-v new-v)))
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

(defn- finalize-state! [state-atom ^Search search stopped-manually?]
  (let [final-stats (james/live-stats search)
        final-status (if stopped-manually? :stopped :done)]
    (swap! state-atom
           (fn [st]
             (-> st
                 (merge final-stats)
                 (assoc :status final-status))))))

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
  (validate-blocking-stop! opts)
  (let [fixed-init? (not (fn? (:init problem)))
        problem-bundle (james/build-problem problem)
        {:keys [^Search search calibrated-temps built-stages]}
        (james/build-search problem-bundle fixed-init? opts)
        history? (get opts :history? true)
        state-atom (atom (initial-state-map calibrated-temps history?))]
    (james/attach-stop-criteria! search (:stop opts) (:minimizing? problem-bundle))
    (attach-listeners! search state-atom problem-bundle opts)
    (when built-stages
      (attach-stage-callbacks! built-stages problem-bundle))
    (try
      (.start search)
      (finalize-state! state-atom search false)
      (finally
        (try (.dispose search) (catch Exception _))))
    @state-atom))

(defn optimize-async
  "Starts a local neighborhood search on a background daemon thread and
   immediately returns a non-blocking SearchRun handle implementing IDeref,
   IRef (supports add-watch / remove-watch), and java.io.Closeable.

   Deref `@run` at any time for a live snapshot (with :solution, :score,
   :history, live :runtime-ms, :time-since-improvement-ms, and :steps).
   Call `(stop! run)` to stop early and dispose resources, or `(await run)`
   to block until completion. Omitting `:stop` is permitted."
  [problem opts]
  (let [fixed-init? (not (fn? (:init problem)))
        problem-bundle (james/build-problem problem)
        {:keys [^Search search calibrated-temps built-stages]}
        (james/build-search problem-bundle fixed-init? opts)
        history? (get opts :history? true)
        state-atom (atom (initial-state-map calibrated-temps history?))
        done-promise (promise)
        lifecycle-lock (Object.)
        v-cancelled (volatile! false)
        v-started (volatile! false)
        run (SearchRun. search state-atom done-promise lifecycle-lock v-cancelled v-started)]
    (james/attach-stop-criteria! search (:stop opts) (:minimizing? problem-bundle))
    (attach-listeners! search state-atom problem-bundle opts)
    (when built-stages
      (attach-stage-callbacks! built-stages problem-bundle))
    (let [worker (Thread.
                  (fn []
                    (let [should-run? (locking lifecycle-lock
                                        (if @v-cancelled
                                          false
                                          (do (vreset! v-started true) true)))]
                      (try
                        (when should-run?
                          (.start search))
                        (catch Throwable t
                          (swap! state-atom assoc :error t))
                        (finally
                          (let [stopped? (boolean @v-cancelled)]
                            (finalize-state! state-atom search stopped?)
                            (try (.dispose search) (catch Exception _))
                            (deliver done-promise @state-atom))))))
                  (str "mister-rogers-" (or (:name opts) (name (or (:strategy opts) :random-descent)))))]
      (.setDaemon worker true)
      (.start worker))
    run))

(defn stop!
  "Cooperatively stops an async SearchRun, waits for clean resource disposal,
   and returns the final result map."
  [^SearchRun run]
  (let [lock (.-lifecycle-lock run)
        ^Search s (.-search run)]
    (locking lock
      (vreset! (.-v-cancelled run) true)
      (when @(.-v-started run)
        (.stop s))))
  ;; Wait for worker thread's finally block to dispose and deliver final state
  @(.-done-promise run))

(defn await
  "Blocks until an async SearchRun finishes (via stop criteria or `stop!`)
   and returns the final result map. Optionally accepts timeout-ms and timeout-val."
  ([^SearchRun run]
   @(.-done-promise run))
  ([^SearchRun run timeout-ms timeout-val]
   (deref (.-done-promise run) timeout-ms timeout-val)))

(defn compare-strategies
  "Benchmarks multiple strategies (and/or neighborhoods) on `problem`.
   `opts` takes:
   - `:strategies` — map of `{label strategy-opts}` (required)
   - `:runs` — number of runs per strategy (default 1)
   - any shared defaults (e.g. `:neighborhood`, `:stop`, `:history?`) merged into
     each strategy's opts map (individual entries in `:strategies` override defaults).

   Returns a map of `{label {:best-score ... :mean-score ... :best-solution ... :runs [...]}}`."
  [problem {:keys [strategies runs] :or {runs 1} :as opts}]
  (when-not (and (map? strategies) (seq strategies))
    (throw (ex-info "compare-strategies requires a non-empty :strategies map" {:opts opts})))
  (let [shared (dissoc opts :strategies :runs)
        minimizing? (= (:goal problem) :minimize)
        better? (if minimizing? < >)]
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
                                    (/ (double (reduce + 0.0 scores)) (double (count scores))))]
                   [label {:best-score (:score best-run)
                           :mean-score mean-score
                           :best-solution (:solution best-run)
                           :runs results}])))
          strategies)))
