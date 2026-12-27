# Advanced Performance Tuning Guide

Mister Rogers is designed so you can prototype a problem in minutes with plain Clojure maps and functions — and then, once you know your formulation works, progressively optimize the hot inner loop to evaluate **hundreds of thousands to millions of moves per second**.

This guide walks through the highest-leverage optimizations in roughly descending order of impact.

---

## 1. Measure Throughput First

Before micro-optimizing, check how many steps (or neighbor evaluations) per second your search is already achieving. Every result map includes `:steps`, `:runtime-ms`, `:accepted-moves`, and `:rejected-moves`:

```clojure
(let [res (mr/optimize prob opts)]
  (printf "Steps/sec: %.0f  Accepted: %d  Score: %s\n"
          (/ (* 1000.0 (:steps res)) (max 1 (:runtime-ms res)))
          (:accepted-moves res)
          (:score res)))
```

*Note on `:steps` across strategies:*
* In `:random-descent`, `:metropolis`, and `:simulated-annealing`, 1 step = 1 neighbor evaluation.
* In `:steepest-descent`, `:tabu`, and `:vnd`, 1 step = an entire scan of `(all-moves sol)` (so multiply `:steps` by neighborhood size to get neighbor evaluations/sec).
* In `:parallel-tempering`, 1 step = `replicas * replica-steps` individual moves (by default, `8 * 100 = 800` moves per step).

---

## 2. Incremental Evaluation (`:score-delta`, `:check-delta`, `:penalty-delta`)

This is almost always the single biggest speedup (typically **10×–100×**).

### Partial Deltas (Optimize Only the Hot Move Types)
If you combine multiple neighborhoods (e.g., `n/combine` or `:vnd`), you do **not** have to write delta math for every move type. Returning `nil` from `:score-delta` automatically falls back to `(score (apply-move move cur-sol))`:

```clojure
:score-delta (fn [move tour cur-len]
               (when (= :two-opt-circular (n/move-type move))
                 (fast-two-opt-delta move tour cur-len)))
```

### Zero-Overhead Stateful Evaluations (`IValued`)
When stateful delta evaluation needs auxiliary data, returning a map `{:value v, :state s}` is convenient and clean. If profiling shows map allocation/lookup is hot, define a `defrecord` implementing `mister-rogers.protocols/IValued` with primitive fields:

```clojure
(require '[mister-rogers.protocols :as p])

(defrecord NearestEval [^double value nearest ^double sum]
  p/IValued
  (eval-value [_] value))
```

Access fields directly with `(.-nearest ^NearestEval cur-eval)` and `(.-sum ^NearestEval cur-eval)` inside `:score-delta` to avoid map lookups and boxing.

### Delta Validation on Hard Constraints
Remember that JAMES checks `:hard-constraints` **before** evaluating `:score`. On problems like [Maximum Clique](examples/max_clique.clj), adding an $O(|C|)$ `:check-delta` turns an $O(|C|^2)$ feasibility check into a linear scan (and $O(1)$ for removals!).

---

## 3. Eliminate Reflection and Boxing in Hot Functions

Always turn on reflection warnings while tuning your problem namespace:

```clojure
(set! *warn-on-reflection* true)
```

Even a single reflection call inside `:score-delta` or `:check-delta` can cut throughput by **10×–30×**.

### Use Primitive Arrays for Numeric Matrices
Lookups like `(get-in dist [i j])` on nested Clojure vectors box indices and traverse two vectors per lookup. Converting your distance or flow matrix once into a primitive `double[][]` (closed over inside your curried score function) gives C-like lookup speed:

```clojure
(defmacro aget2 [a i j]
  `(aget ^"[D" (aget ~(with-meta a {:tag "[[D"}) ~i) ~j))

(defn tsp-score-delta [{:keys [^"[[D" distances ^long n]}]
  (fn [move tour ^double cur-len]
    ;; `distances` and `n` are closed over with primitive hints
    ...))
```

### Prefer `loop`/`recur` Over Lazy Seqs in Inner Loops
Inside `:score` or `:score-delta`, lazy sequence pipelines (`for`, `map`, `filter`, `apply +`) allocate sequence cons cells and box numbers on every candidate move. Replacing them with a primitive `loop`/`recur` (see `layout-score-delta` in [keyboard_layout.clj](examples/keyboard_layout.clj)) eliminates allocation completely.

### Primitive Access on Built-in Move Records
Built-in moves like `Swap`, `TwoOpt`, `TwoOptCircular`, and `Insert` store `^long` primitive fields. Instead of keyword destructuring `{:keys [i j]}`, you can type-hint the record directly in hot `:score-delta` functions:

```clojure
(import '[mister_rogers.neighborhood TwoOptCircular])

(fn [^TwoOptCircular move tour ^double cur-len]
  (let [i (.-i move)
        j (.-j move)]
    ...))
```

---

## 4. Choosing the Right Tabu Format & Neighborhood Size

In `:tabu`, `isTabu` is called on **every candidate move** in `all-moves` on **every step**:

* **Avoid unnecessary `apply-move` calls**:
  * Omitting `:tabu` (`FullTabuMemory`) and the 2-arity `(fn [move sol] ...)` form both call `apply-move` on every candidate move.
  * For $O(1)$ persistent moves (`n/swap`, `n/single-assign`, `n/subset-swap`), that overhead is modest (~50–100 ns per move).
  * For $O(n)$ moves (like `n/two-opt-circular` on a 500-city tour), calling `apply-move` on every candidate defeats your $O(1)$ `:score-delta`. Switch to either the **1-arity `(fn [move] ...)`** form or the **directed `{:record ... :check ...}`** map — neither ever calls `apply-move` during checking!
* **Large neighborhoods in Tabu**: If `(count (all-moves sol))` is in the thousands, try `:first-improvement? true` (`FirstImprovementTabuSearch`), which accepts the first improving admissible neighbor instead of scanning the entire neighborhood on every step.
* **Huge neighborhoods**: Once neighborhood size exceeds ~10,000 moves per step, sampling strategies (`:simulated-annealing`, `:parallel-tempering`, `:vns`) usually outperform exhaustive-scan strategies (`:tabu`, `:steepest-descent`).

---

## 5. Zero-Allocation Custom Moves & Neighborhoods

For 95% of problems, custom neighborhood maps (`{:random-move ... :apply-move ...}`) are fast enough. When you are generating millions of moves per second and want to avoid `BoundMove` wrapper allocation and metadata overhead, implement `mister-rogers.protocols/IMove`, `IMoveType`, and `INeighborhood` directly with `deftype`:

```clojure
(require '[mister-rogers.protocols :as p])

(deftype BitFlip [^long idx]
  p/IMove
  (apply-move [_ bits] (update bits idx bit-xor 1))
  p/IMoveType
  (move-type [_] :bit-flip)
  Object
  (equals [this other]
    (and (instance? BitFlip other) (== idx (.-idx ^BitFlip other))))
  (hashCode [_] (Long/hashCode idx)))
```

Implementing `equals` and `hashCode` on your `deftype` ensures it still works accurately with Tabu memory and move caches.

---

## 6. Tuning Multi-Core `:parallel-tempering`

1. **Always use `mister-rogers.random` in `:init` and custom neighborhoods**: `clojure.core/rand`, `rand-int`, and `shuffle` share a single `java.util.Random` with an atomic CAS loop (`AtomicLong`), which creates heavy thread contention across 8 replicas. `mister-rogers.random` uses `ThreadLocalRandom/current` with zero contention.
2. **Keep `:score` and `:score-delta` strictly thread-safe**: Replicas run concurrently on separate threads. Never mutate a shared Clojure `atom` or Java array inside `:score` or `:score-delta`!
3. **Tune `:replicas` and `:replica-steps`**:
   * Match `:replicas` to your physical CPU core count (typically `6`–`12`; default `8`).
   * **Increase `:replica-steps` on fast $O(1)$ delta problems**: By default, JAMES's `ParallelTempering` pauses all replicas to attempt temperature swaps every 100 moves (`:replica-steps 100`). When each move takes only ~200 nanoseconds, synchronizing threads every 100 moves (~20 µs!) means threads spend most of their time coordinating instead of searching. Setting `:replica-steps 1000` or `:replica-steps 5000` can boost throughput by **5×–10×** on fast problems!

```clojure
(mr/optimize tsp-problem
             {:strategy      :parallel-tempering
              :neighborhood  n/two-opt-circular
              :replicas      8
              :replica-steps 2000
              :stop          {:max-runtime [5 :seconds]}})
```

---

## 7. Manual Temperature Tuning

Automatic temperature calibration is a great starting point, and every auto-calibrated run returns `:calibrated-temps` in its result map:

```clojure
(:calibrated-temps res)
;; => {:min-temp 2.998E-5, :max-temp 0.0300}
```

Once you have a baseline, you can often squeeze out better solution quality by tightening `:min-temp` and `:max-temp` manually:
* **If `:parallel-tempering` finds good solutions slowly**: `:max-temp` may be too cold (replicas stuck in local basins) — try raising `:max-temp` by 2×–5×.
* **If `:parallel-tempering` bounces around and fails to polish the final few percent**: `:min-temp` may be too hot — try lowering `:min-temp` by 10× (or pipe `:parallel-tempering` into `:steepest-descent` / `:vnd` via `:piped`!).
* **For `:simulated-annealing` in open-ended `optimize-async` runs** (where neither `:max-steps` nor `:max-runtime` is set): pass an explicit `:cooling` multiplier (e.g., `:cooling 0.99995`) matched to your expected number of steps.

---

## 8. Reducing Memory & Observer Overhead

* **Disable `:history?` for giant solutions**: If each solution is megabytes in size and thousands of tiny improvements occur, pass `:history? false` so old solutions are immediately garbage-collected.
* **Avoid `:on-step` on fast loops**: `:on-step` runs on every single search step and constructs a snapshot map. Prefer `:on-best` (fires logarithmically often) or polling `@run` on a timer in `optimize-async`.
* **Start from a greedy heuristic**: If random initial solutions are far from good regions, pass a fast randomized-greedy construction function as `:init` (or a single pre-computed solution value) so the search spends its entire time budget refining strong candidates.
