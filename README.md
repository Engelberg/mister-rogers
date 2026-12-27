# Mister Rogers

*"It's a beautiful day in the neighborhood..."*

Mister Rogers is a declarative Clojure library for discrete optimization via **local neighborhood search**, built on top of the Java [JAMES](https://www.jamesframework.org/) (*JAva MEtaheuristics Search*) framework.

## What is Local Neighborhood Search?

Many real-world problems aren't just about finding *an* answer — they're about finding the *best* answer out of an astronomically large number of possibilities. Think of routing a delivery truck through 200 cities, assigning 80 conference talks to rooms and time slots while juggling dozens of speaker and attendee preferences, picking the most genetically diverse subset of 50 crops from a bank of 1,000, or laying out keys on a custom keyboard to minimize finger travel.

If you have used exact solvers (like SAT, constraint programming, or integer programming — for example, [Rolling Stones](https://github.com/Engelberg/rolling-stones)), you know how powerful they are when you want a *proven* optimal solution to a problem with clean logical or linear integer constraints. But exact solvers hit a wall when:

* **Your objective is nonlinear, floating-point, statistical, or a black-box simulation** (e.g., average distance to nearest neighbor, quadratic interaction energies, or the output of an arbitrary Clojure function).
* **Your problem is too large to prove optimality** (hundreds of cities, thousands of items), and you'd rather have a *very good* answer in two seconds than wait three days for a *perfect* one.
* **Your problem is packed with competing soft preferences** where you want to minimize total unhappiness rather than satisfy every preference simultaneously.

**Local neighborhood search** takes a completely different approach. Instead of trying to analyze the entire search space mathematically, you tell Mister Rogers just three things:

1. **How to create a starting candidate solution** (even a random, terrible one).
2. **How to score a candidate solution** (any Clojure function returning a number, along with whether you want to minimize or maximize it).
3. **What small tweaks ("moves") turn one solution into a nearby "neighbor"** (for example, swapping two items, reversing a segment of a route, or moving a talk to another room).

From there, Mister Rogers applies a suite of battle-tested optimization strategies — from simple hill climbing to **Tabu Search**, **Simulated Annealing**, **Parallel Tempering**, and **Variable Neighborhood Search** — rapidly exploring millions of neighbors to find high-quality solutions. Because it is an *anytime* approach, it produces a valid answer almost immediately and keeps improving it for as long as you're willing to let it run.

## Quickstart

Mister Rogers requires Clojure 1.12 or later.

Add the following dependency to your `project.clj`:

```clojure
[mister-rogers "0.1.0-SNAPSHOT"]
```

Require the core namespace, along with the built-in neighborhoods and thread-safe random helpers:

```clojure
(ns example.core
  (:require [mister-rogers.core :as mr]
            [mister-rogers.neighborhood :as n]
            [mister-rogers.random :as rng]))
```

### Your First Optimization Problem

Let's start with a classic, easy-to-visualize problem: **Balanced Partitioning**. Suppose we have a collection of tasks with different durations, and we want to split them into 3 teams so that the teams' total workloads are as balanced as possible (minimizing the difference between the heaviest and lightest team).

We can represent a candidate solution as a vector of team assignments — e.g., `[0 2 1 0 2 ...]` where entry `i` is the team (`0`, `1`, or `2`) assigned to task `i`.

```clojure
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
```

Now we just pick a neighborhood — here, `(n/single-assign [0 1 2])` (which moves one task to a different team) combined with `n/pair-swap` (which swaps two tasks between teams) — and call `mr/optimize`. Since we know a perfectly balanced partition has an imbalance of `0`, we can pass `:target-score 0` alongside `:max-runtime` so the search stops immediately if it hits perfection:

```clojure
=> (mr/optimize partition-problem
                {:neighborhood (n/combine [(n/single-assign [0 1 2]) n/pair-swap])
                 :stop         {:max-runtime  [1 :second]
                                :target-score 0}})
{:status :done,
 :solution [2 0 1 2 1 0 2 0 1 2 0 1 2 0 1],
 :score 0,
 :runtime-ms 3,
 :time-since-improvement-ms 0,
 :steps 48,
 :accepted-moves 11,
 :rejected-moves 37,
 :history [{:solution [0 1 1 2 0 2 1 0 1 2 1 0 2 1 0],
            :score 62, :runtime-ms 1, :delta-ms 1, :step 0, :timestamp #inst "..."}
           ...
           {:solution [2 0 1 2 1 0 2 0 1 2 0 1 2 0 1],
            :score 0, :runtime-ms 3, :delta-ms 1, :step 48, :timestamp #inst "..."}]}
```

Within 3 milliseconds and 48 steps, Mister Rogers found a perfectly balanced partition with a score of `0` and stopped right away!

Notice how `partition-problem` is just a plain Clojure map with three keys:
* `:goal` — `:minimize` or `:maximize`.
* `:init` — a 0-arity function that generates a starting solution (or a fixed starting solution value if you want to begin from a specific candidate, such as a greedily-constructed solution or the result of an earlier run).
* `:score` — a 1-arity function that evaluates a solution and returns a number.

We used `mister-rogers.random` (`rng/uniform`) instead of `clojure.core/rand-int` because `mister-rogers.random` is backed by Java's `ThreadLocalRandom` — which is both faster and avoids lock contention when you run multi-threaded strategies like Parallel Tempering.

### Reusable Problem Builders (Curried Closures)

Notice that Mister Rogers never threads a separate `data` argument through your callbacks — your functions are just plain Clojure closures. When you want to run the same problem definition across multiple datasets, the idiomatic pattern is to write curried helper functions:

```clojure
(defn partition-init [durations k]
  (fn [] (mapv (fn [_] (rng/uniform 0 k)) durations)))

(defn partition-score [durations k]
  (let [zeros (vec (repeat k 0))]
    (fn [assignment]
      (let [totals (reduce-kv (fn [acc idx team]
                                (update acc team + (durations idx)))
                              zeros
                              assignment)]
        (- (apply max totals) (apply min totals))))))

(defn make-partition-problem [durations k]
  {:goal  :minimize
   :init  (partition-init durations k)
   :score (partition-score durations k)})
```

This keeps every callback signature across problems, constraints, and neighborhoods clean and uniform.

---

## Working with the Output

`mr/optimize` returns a plain Clojure map describing the best solution found and statistics about the run:

* `:status` — `:done` (a stop criterion triggered), `:stopped` (manually stopped via `mr/stop!`), or `:running` (when inspecting an in-progress async run).
* `:solution` — the best valid Clojure solution found (or `nil` if no valid solution was ever encountered).
* `:score` — numeric score of `:solution`.
* `:penalties` — *(included when the problem defines `:soft-constraints`)* a map from each soft constraint's `:name` to its penalty on `:solution`, making it easy to see which preferences are contributing to `:score`.
* `:runtime-ms` — total elapsed time in milliseconds.
* `:time-since-improvement-ms` — milliseconds elapsed since `:solution` last improved.
* `:steps`, `:accepted-moves`, `:rejected-moves` — search counters.
* `:history` — a vector of every improved solution discovered during the run, each entry containing `:solution`, `:score`, `:runtime-ms`, `:delta-ms` (time elapsed since the *previous* improvement), `:step`, and `:timestamp`.

Seeing `:history` with `:runtime-ms` and `:delta-ms` makes it easy to tell at a glance whether a search is still actively improving or has plateaued. If your solutions are very large and you don't want to keep every historical improvement in memory, pass `:history? false` in the options map.

---

## Interactive & Async Optimization at the REPL

For harder problems, you may want to kick off a search for several minutes while continuing to work at the REPL, peeking at the improvements as they roll in, and stopping early once the score looks good enough.

`mr/optimize-async` starts the search on a background thread and immediately returns a derefable handle (behaving like a read-only atom — `@run` **never blocks**):

```clojure
(def run
  (mr/optimize-async my-problem
                     {:strategy     :parallel-tempering
                      :neighborhood n/two-opt-circular
                      :stop         {:max-runtime [5 :minutes]}}))
```

At any point, dereference `@run` to see the live state, including every improvement in `:history` and live `:runtime-ms` / `:time-since-improvement-ms`:

```clojure
=> (select-keys @run [:status :score :runtime-ms :time-since-improvement-ms :steps])
{:status :running,
 :score 142.8,
 :runtime-ms 18420,
 :time-since-improvement-ms 12105,
 :steps 942180}

;; Inspect the improvement curve so far:
=> (mapv #(select-keys % [:score :runtime-ms :delta-ms]) (:history @run))
[{:score 412.1, :runtime-ms 2,    :delta-ms 2}
 {:score 289.4, :runtime-ms 18,   :delta-ms 16}
 {:score 175.0, :runtime-ms 610,  :delta-ms 592}
 {:score 142.8, :runtime-ms 6315, :delta-ms 5705}]
```

When you're satisfied (or want to try a different strategy), call `mr/stop!` to gracefully stop the background search, dispose of its underlying JAMES threads, and return the final snapshot:

```clojure
=> (def final (mr/stop! run))
```

A few extra conveniences for `optimize-async`:
* **Omitting `:stop` is allowed** in `optimize-async` — the search will simply run until you call `(mr/stop! run)`.
* **`(mr/await run)`** blocks until an async run finishes on its own and returns the final map.
* **`add-watch` / `remove-watch`** work directly on `run`, firing whenever a new best solution is found or the search stops.
* **`with-open`** is supported (`run` implements `java.io.Closeable`, calling `stop!` on exit).

---

## Escaping Local Optima: Search Strategies

When you omit `:strategy`, Mister Rogers defaults to `:random-descent` (random hill climbing): at each step, pick a random neighbor; if it's better, move there; otherwise stay put.

Hill climbing is blazingly fast, **but** on rugged optimization landscapes it gets trapped in **local optima** — solutions where every single small tweak makes things worse, even though a much better solution exists across the valley.

The real power of Mister Rogers (and JAMES) is that once you've defined your problem and neighborhood, you can swap in sophisticated metaheuristics simply by changing `:strategy`.

### Descent Baselines: `:random-descent` and `:steepest-descent`

* **`:random-descent`** — Samples one random move per step and accepts it if it improves the current solution. Great when neighborhoods are huge.
* **`:steepest-descent`** — Evaluates *every* move in the neighborhood and moves to the single best one. Terminates automatically as soon as it reaches a local optimum (so `:stop` is optional). Great for polishing a solution at the end of another search.

### Parallel Tempering (`:parallel-tempering`) — The General-Purpose Workhorse

If you're not sure which strategy to try first on a hard problem, try **`:parallel-tempering`**.

It runs several search "replicas" concurrently across your CPU cores at different "temperatures" — hot replicas willingly accept worse moves to climb out of valleys and roam freely across the search space, while cold replicas zoom in greedily on the best solutions. Periodically, adjacent replicas probabilistically swap their states so promising discoveries from hot replicas trickle down to cold replicas to be refined.

```clojure
(mr/optimize tsp-problem
             {:strategy     :parallel-tempering
              :neighborhood n/two-opt-circular
              :replicas     8 ;; default: 8
              :stop         {:max-runtime [10 :seconds]}})
```

Historically, the biggest annoyance with temperature-based algorithms (Parallel Tempering and Simulated Annealing) is choosing `:min-temp` and `:max-temp`, since good values depend completely on the numeric scale of your objective function.

In Mister Rogers, if you omit `:min-temp` and `:max-temp` (or `:temp` for `:metropolis`), Mister Rogers automatically calibrates them for you by sampling random moves from initial solutions before starting the search. The calibrated values are reported in `:calibrated-temps` in the result map if you ever want to inspect or tune them manually.

### Simulated Annealing (`:simulated-annealing`) and Metropolis (`:metropolis`)

* **`:simulated-annealing`** — Classic single-threaded cooling search. Accepts worsening moves with probability $e^{-|\Delta|/T}$ as temperature $T$ cools from `:max-temp` down to `:min-temp` (auto-calibrated if omitted).
* **`:metropolis`** — Fixed-temperature Boltzmann search (`:temp`, auto-calibrated if omitted).

### Tabu Search (`:tabu`)

**Tabu Search** explores the entire neighborhood at every step (like `:steepest-descent`), **except** it always moves to the best *non-forbidden* neighbor — even if that neighbor is worse than the current solution! To prevent the search from immediately stepping back and cycling forever, it maintains a short-term **tabu memory** of recently visited solutions or move attributes. *(If a forbidden move achieves a new global best score, JAMES's built-in aspiration criterion overrides the restriction and accepts it anyway.)*

Tabu Search is especially strong on problems with medium-sized neighborhoods like **Quadratic Assignment (QAP)**, **Keyboard Layout Optimization**, **Timetabling**, and **Subset Selection**.

```clojure
(mr/optimize qap-problem
             {:strategy     :tabu
              :neighborhood n/swap
              :tabu-size    12
              :stop         {:max-runtime [10 :seconds]}})
```

Pass `:first-improvement? true` to use JAMES's `FirstImprovementTabuSearch`, which accepts the first improving non-tabu neighbor it finds instead of scanning the whole neighborhood on every step.

#### Configuring Tabu Memory: `:tabu-size` and `:tabu`

A fixed `:tabu-size` (say `12`) keeps items forbidden for 12 steps. You can also pass a `[min max]` range like `:tabu-size [8 12]` to assign each recorded entry a **randomized tenure** in that range (the key trick behind Taillard's *Robust Tabu Search*, which prevents accidental synchronization with fixed-length cycles).

The `:tabu` key controls *what* is remembered as forbidden, offering four levels that let you trade off conciseness against speed:

1. **Omitted (default — Full-Solution Memory)**
   Forbids revisiting any of the last `:tabu-size` *complete* solutions. Zero configuration, works on any problem. Conceptually equivalent to recording the solution you just left and checking whether a candidate move would land on a remembered solution.
   *Limitation:* Checking requires applying each candidate move, and forbidding only exact full solutions is weaker at preventing oscillation than forbidding move attributes.

2. **1-arity function `(fn [move] ...)` — Move-Only Attributes (Fast, No `apply-move`)**
   Returns a collection of Clojure values (attributes) extracted solely from `move`. Because it never needs the resulting solution, Mister Rogers **never calls `apply-move`** while scanning candidate moves.
   ```clojure
   ;; Subset selection: don't add or remove the same item again for 10 steps
   {:strategy     :tabu
    :neighborhood (n/subset-swap all-items)
    :tabu-size    10
    :tabu         (fn [{:keys [add remove]}] [add remove])}
   ```

3. **2-arity function `(fn [move sol] ...)` — Unified Attributes (Concise, Works for Directed Rules)**
   When recording an accepted move, `sol` is the solution moved *from* (`prev-sol`). When checking a candidate move, `sol` is the solution it would move *to* (`next-sol`). This single function handles both symmetric and **directed** rules cleanly:
   ```clojure
   ;; Keyboard layout (QAP): if key A leaves slot i and B leaves slot j,
   ;; forbid moving A back into i or B back into j, while allowing them to move elsewhere.
   {:strategy     :tabu
    :neighborhood n/swap
    :tabu-size    [8 12]
    :tabu         (fn [{:keys [i j]} sol] [[(sol i) i] [(sol j) j]])}
   ```
   *Performance note:* Because checking passes `next-sol`, Mister Rogers calls `apply-move` on each candidate move. That's very cheap (~50–100 ns) for $O(1)$ persistent-vector swaps or map `assoc`s, but slow for $O(n)$ moves like 2-opt reversals.

4. **Directed map `{:record ..., :check ...}` — Fast Directed Attributes (No `apply-move`)**
   When you want directed rules *without* calling `apply-move` on every candidate move, provide `:record` (called with `[move prev-sol]`) and `:check` (called with `[move cur-sol]`, *before* the move is applied):
   ```clojure
   ;; Same Keyboard layout (QAP) rule, with zero apply-move allocations during checking:
   {:strategy     :tabu
    :neighborhood n/swap
    :tabu-size    [8 12]
    :tabu         {:record (fn [{:keys [i j]} prev-sol] [[(prev-sol i) i] [(prev-sol j) j]])
                   :check  (fn [{:keys [i j]} cur-sol]  [[(cur-sol i) j]  [(cur-sol j) i]])}}
   ```

5. **Custom State Machine `{:init ..., :tabu? ..., :register ...}` — Full Control**
   For advanced algorithms like **Reactive Tabu Search** (dynamically growing/shrinking tenure when revisits occur) or partial-overlap rules, supply a pure functional state machine:
   * `:init` — initial immutable memory state (e.g. `{:step 0 :expires {}}`), reset automatically on restart.
   * `:tabu?` — `(fn [mem move cur-sol] ...)` returning a boolean.
   * `:register` — `(fn [mem move prev-sol new-sol] ...)` returning the next `mem` state.

### Multi-Neighborhood Search: `:vnd` and `:vns`

Sometimes a single kind of move isn't enough — small moves are fast for fine-tuning, while larger moves are needed to jump out of local optima.

* **Variable Neighbourhood Descent (`:vnd`)** — Runs Steepest Descent on the first neighborhood until stuck, then tries the second neighborhood (jumping back to the first whenever an improvement is found), and so on:
  ```clojure
  (mr/optimize tsp-problem
               {:strategy      :vnd
                :neighborhoods [n/swap n/insert n/two-opt-circular]
                :stop          {:max-runtime [10 :seconds]}})
  ```

* **Variable Neighbourhood Search (`:vns`)** — Repeatedly "shakes" the current best solution using progressively larger `:shaking` neighborhoods, then runs a nested `:local-search` to polish the shaken solution:
  ```clojure
  (mr/optimize tsp-problem
               {:strategy     :vns
                :shaking      [n/swap n/two-opt-circular double-bridge-neighborhood]
                :local-search {:strategy     :steepest-descent
                               :neighborhood n/two-opt-circular}
                :stop         {:max-runtime [10 :seconds]}})
  ```

### Piped / Multi-Phase Search (`:piped`)

`:piped` chains multiple search strategies sequentially, feeding the best solution from each stage as the starting solution of the next. A very effective pattern is running a global explorer like Parallel Tempering, followed by a deterministic polish like Steepest Descent or VND:

```clojure
(mr/optimize tsp-problem
             {:strategy     :piped
              :neighborhood n/two-opt-circular ;; inherited by stages that omit :neighborhood
              :stages       [{:strategy :parallel-tempering
                              :replicas 8
                              :stop     {:max-runtime [8 :seconds]}}
                             {:strategy :steepest-descent
                              :stop     {:max-runtime [2 :seconds]}}]})
```

### Baselines: `:random-search` and `:exhaustive`

* **`:random-search`** — Repeatedly calls `:init` and tracks the best random solution. Useful as a sanity check to verify your neighborhood search is actually outperforming random guessing!
* **`:exhaustive`** — Evaluates every solution in `:solutions-seq` to find the proven global optimum on tiny test instances (great for verifying your `:score` and `:score-delta`).

### Comparing Strategies Side-by-Side (`mr/compare-strategies`)

Because every strategy accepts the exact same problem map, `mr/compare-strategies` lets you benchmark several strategies (and/or neighborhoods) across multiple runs in one call. Any top-level keys like `:neighborhood` or `:stop` act as shared defaults that individual entries in `:strategies` can override:

```clojure
=> (mr/compare-strategies tsp-problem
                          {:neighborhood n/two-opt-circular ;; default for strategies that omit it
                           :strategies   {:rd   {:strategy :random-descent}
                                          :pt   {:strategy :parallel-tempering :replicas 8}
                                          :tabu {:strategy :tabu :tabu-size 30}
                                          :vnd  {:strategy      :vnd
                                                 :neighborhoods [n/swap n/insert n/two-opt-circular]}}
                           :stop         {:max-runtime [5 :seconds]}
                           :runs         5})
{:rd   {:best-score 168.4, :mean-score 174.2, :best-solution [...], :runs [...]},
 :pt   {:best-score 142.8, :mean-score 143.1, :best-solution [...], :runs [...]},
 :tabu {:best-score 145.0, :mean-score 146.7, :best-solution [...], :runs [...]},
 :vnd  {:best-score 144.2, :mean-score 146.1, :best-solution [...], :runs [...]}}
```

---

## Neighborhoods and Moves

### Built-in Neighborhoods (`mister-rogers.neighborhood`)

Built-in neighborhoods return typed `defrecord` moves that implement `apply-move` and `n/move-type`, so they are fast, self-documenting via keyword destructuring, and compose effortlessly.

#### Permutation / Vector Neighborhoods (solutions are vectors)
* `n/swap` — swaps two indices `i < j`. Move: `->Swap {:i i :j j}` (`move-type` `:swap`).
* `n/two-opt` — reverses contiguous subsequence `i..j` (`i < j`). Move: `->TwoOpt {:i i :j j}` (`move-type` `:two-opt`).
* `n/two-opt-circular` — reverses subsequence `i..j`, wrapping around the end of the vector when `i > j` (ideal for cyclic tours like TSP). Move: `->TwoOptCircular {:i i :j j}` (`move-type` `:two-opt-circular`).
* `n/insert` — removes the element at `from` and inserts it at `to`. Move: `->Insert {:from from :to to}` (`move-type` `:insert`).

#### Subset Neighborhoods (solutions are Clojure sets `#{...}`)
* `(n/subset-swap domain)` — fixed-size swap: removes one selected item and adds one unselected item from `domain`. Move: `->SubsetSwap {:add x :remove y}` (`move-type` `:subset-swap`).
* `(n/subset-perturbation domain {:min-size lo :max-size hi})` — adds, removes, or swaps items while respecting size bounds. Moves: `->SubsetAdd {:add x}`, `->SubsetRemove {:remove y}`, `->SubsetSwap {:add x :remove y}`.

#### Discrete Assignment Neighborhoods (solutions are maps `{k v}` or vectors `[v0 v1 ...]`)
* `(n/single-assign domain-or-fn)` — changes one key/index to a different valid value (`domain-or-fn` may be a collection of values shared by all keys, a map `{k valid-vals}`, or `(fn [k] valid-vals)`). Move: `->Assign {:k k :val v}` (`move-type` `:assign`).
* `n/pair-swap` — swaps the values of two keys/indices. Move: `->PairSwap {:k1 k1 :k2 k2}` (`move-type` `:pair-swap`).

### Combining Neighborhoods (`n/combine` and `n/combine-uniform`)

Because built-in moves know how to apply themselves, you can combine any neighborhoods into a single neighborhood:

```clojure
;; Equal probability of picking a swap or an insert (50/50):
(n/combine [n/swap n/insert])

;; Custom sampling weights (70% single-assign, 30% pair-swap):
(n/combine {(n/single-assign all-slots) 0.7
            n/pair-swap                 0.3})

;; Uniform across ALL individual moves (weighted proportionally to each neighborhood's move count):
(n/combine-uniform [n/swap n/insert])
```

`n/combine-uniform` uses each neighborhood's exact move count (an $O(1)$ formula on all built-in neighborhoods, or an optional `:num-moves (fn [sol] ...)` on custom neighborhoods, falling back to `(count (all-moves sol))`) so every individual move across the union is equally likely to be chosen.

Both `n/combine` and `n/combine-uniform` work with **any** neighborhood — built-in neighborhoods, custom move-based maps (`{:random-move ... :apply ...}`), and quick-prototype neighbor maps (`{:random-neighbor ...}`) alike — automatically dispatching each move to the right `:apply` function while still passing your original move values to `:score-delta` and `:tabu`.

If you write a `:score-delta` for a combined neighborhood, dispatch cleanly using `(n/move-type move)`:

```clojure
:score-delta (fn [move sol cur-score]
               (case (n/move-type move)
                 :assign    (assign-delta move sol cur-score)
                 :pair-swap (pair-swap-delta move sol cur-score)))
```

### Writing Custom Neighborhoods

When your problem has domain-specific structure (like multi-route vehicle routing or tree edits), writing a custom neighborhood takes just a plain map.

#### Quick Prototyping Shorthand (No Move Type Needed)

If you just want to experiment without inventing a move representation or writing `:score-delta` yet, return neighboring solutions directly:

```clojure
{:random-neighbor (fn [sol] ...)   ;; needed by Random Descent, SA, Parallel Tempering, VNS shaking
 :all-neighbors   (fn [sol] ...)}  ;; needed by Steepest Descent, Tabu, VND
```

#### Full Move-Based Neighborhood (Supports `:score-delta` and Attribute Tabu)

A move can be **any Clojure value** (a map, vector, keyword, or your own `defrecord`). If you plan to combine your custom neighborhood with others and dispatch via `(n/move-type move)`, you can include an optional `:move-type` keyword on the neighborhood map (attached as metadata on returned moves, which works for any metadata-supporting move value like vectors, maps, sets, or records):

```clojure
(def double-bridge-neighborhood
  {:move-type   :double-bridge
   :random-move (fn [tour]
                  ;; pick 4 sorted cut points [a b c d]
                  (let [[a b c d] (sort (take 4 (rng/shuffle (range (count tour)))))]
                    [a b c d]))
   :apply       (fn [[a b c d] tour]
                  (vec (concat (subvec tour 0 a)
                               (subvec tour c d)
                               (subvec tour b c)
                               (subvec tour a b)
                               (subvec tour d))))})
```

You only need to provide `:random-move` or `:all-moves` for the strategies you intend to use — Mister Rogers will give you a clear error message upfront if a strategy requires one you didn't supply.

---

## Hard and Soft Constraints

Many problems have rules that **must never be broken** (*hard constraints*) alongside preferences that **carry a cost when broken** (*soft constraints*).

Consider scheduling conference talks into time slots (where a solution is a map `{talk-id [room time]}`):
* **Hard constraint**: No two talks in the same room at the same time; every speaker is available during their assigned slot.
* **Soft constraints**: Penalize putting two talks on the same track at the same time (`+50` per conflict), or putting a popular talk in a small room (`+20` per overflow).

```clojure
(def conference-problem
  {:goal  :minimize
   :init  (conference-init talks rooms times)
   :score (fn [sched] 0.0) ;; purely driven by soft constraint penalties
   :hard-constraints
   [{:name  :no-room-double-booking
     :check (fn [sched] (apply distinct? (vals sched)))}
    {:name  :speaker-availability
     :check (fn [sched] (every? speaker-available? sched))}]
   :soft-constraints
   [{:name    :same-track-conflict
     :penalty (fn [sched] (* 50.0 (count-track-conflicts talks sched)))}
    {:name    :room-capacity
     :penalty (fn [sched] (* 20.0 (total-seat-overflow talks rooms sched)))}]})
```

* **Hard constraints** use `:check` (returning truthy/falsy). Neighbors that violate any hard constraint are rejected immediately, so any non-nil `:solution` returned by Mister Rogers is guaranteed to satisfy every hard constraint.
* **Soft constraints** use `:penalty` (returning `0` when satisfied, or a positive penalty number when violated). Penalties are automatically added to `:score` when minimizing (or subtracted when maximizing), and a breakdown map is reported under `:penalties` in the result (e.g., `{:same-track-conflict 50, :room-capacity 0}`).
* Both constraint types optionally accept `:check-delta` / `:penalty-delta` for fast incremental updates, with the exact same `[move sol cur-val]` signature as `:score-delta`.

> **Modeling tip (Hard vs. Soft constraints):** Because hard constraints act as strict walls — invalid neighbors are never accepted — your `:init` function should generally produce a valid starting solution (or be one move away from one). If valid solutions are hard to construct up front and you want the search to be able to walk *through* infeasible intermediate states on its way to a valid solution, model that rule as a **soft constraint with a large penalty** instead of a hard constraint.

---

## Speeding Things Up: Incremental (Delta) Evaluation

In local search, `:score` is called on every candidate move — often hundreds of thousands or millions of times per second. If scoring a 500-city TSP tour from scratch takes $O(n)$ time, but reversing one segment with 2-opt only changes **two edges** in $O(1)$ time, adding `:score-delta` can easily give you a **50x–100x speedup**!

### Basic Delta Evaluation

`:score-delta` takes `[move cur-sol cur-eval]` and returns the new score (or `nil` to fall back automatically to full `:score` — handy when combining multiple move types and only optimizing the hottest ones). `:score` is then only called once on the initial solution, and `:score-delta` handles every subsequent neighbor:

```clojure
(defn tsp-score-delta [dist]
  (let [n (count dist)]
    (fn [{:keys [i j]} tour cur-len]
      (if (or (== (rem (inc j) n) i) (== (rem (+ 2 j) n) i))
        cur-len ;; reversing the whole tour leaves its length unchanged
        (let [before (tour (rem (+ n (dec i)) n))
              first- (tour i)
              last-  (tour j)
              after  (tour (rem (inc j) n))]
          (+ (- cur-len
                (get-in dist [before first-])
                (get-in dist [last- after]))
             (get-in dist [before last-])
             (get-in dist [first- after])))))))

(def tsp-problem
  {:goal        :minimize
   :init        (tsp-init dist)
   :score       (tsp-score dist)
   :score-delta (tsp-score-delta dist)})
```

### Stateful Delta Evaluation (Rich Evaluations)

Sometimes the numeric score alone isn't enough to compute a fast delta — you also need some auxiliary bookkeeping from the current solution. For example, in **Core Subset Selection**, suppose you want to maximize the *average distance from each selected item to its nearest neighbor in the subset*. To update that incrementally when one item is swapped, it helps to remember a map of `{item {:nearest other :dist d}}`.

Instead of returning a bare number from `:score` and `:score-delta`, simply return a map containing `:value` plus whatever auxiliary state you need:

```clojure
{:score       (fn [subset]
                (let [nearest (compute-nearest-map dist subset)]
                  {:value   (avg-nearest-dist nearest)
                   :nearest nearest}))
 :score-delta (fn [{:keys [add remove]} subset {:keys [nearest]} ]
                (let [nearest' (update-nearest-map dist subset nearest add remove)]
                  {:value   (avg-nearest-dist nearest')
                   :nearest nearest'}))}
```

Mister Rogers automatically extracts `:value` for JAMES while passing your full evaluation map back as `cur-eval` on the next step!

*(For squeezing out even more speed — primitive `double[][]` arrays, `deftype` moves, and avoiding boxing — see the upcoming Advanced Performance Tuning guide.)*

---

## Stop Criteria and Callbacks

### Stop Criteria (`:stop`)

Pass any combination of stop criteria in `:stop` (the search stops as soon as *any* criterion is met):

```clojure
:stop {:max-runtime                   [10 :seconds]  ;; bare number defaults to seconds (e.g. 10 or 0.5)
       :max-time-without-improvement  [2 :seconds]
       :max-steps                     1000000
       :max-steps-without-improvement 50000
       :min-delta                     1e-6
       :target-score                  0.0}           ;; stop once a valid solution reaches or beats target
```

* **Time units**: Both singular and plural forms (and short aliases) are accepted: `:nanosecond`/`:nanoseconds`, `:microsecond`/`:microseconds`, `:millisecond`/`:milliseconds`/`:ms`, `:second`/`:seconds`/`:s`, `:minute`/`:minutes`/`:m`, `:hour`/`:hours`/`:h`, `:day`/`:days`/`:d`. A plain number without a unit (e.g., `:max-runtime 5` or `:max-runtime 0.5`) defaults to seconds.
* **Required `:stop` in blocking `optimize`**: For strategies that do not terminate on their own (`:random-descent`, `:parallel-tempering`, `:simulated-annealing`, `:metropolis`, `:tabu`, `:vns`, `:random-search`), calling blocking `mr/optimize` without `:stop` throws an error so you don't accidentally hang your REPL. Naturally terminating strategies (`:steepest-descent`, `:vnd`, `:exhaustive`) and `mr/optimize-async` allow omitting `:stop`.

### Progress Callbacks

Lifecycle callbacks can be passed in `opts` to both `mr/optimize` (useful for watching progress during a blocking run) and `mr/optimize-async` (as well as inside individual `:stages` of `:piped` or individual entries in `mr/compare-strategies`):

```clojure
{:progress? true                           ;; built-in REPL printer for each new best score
 :on-start  (fn [state] ...)               ;; called when the search starts
 :on-best   (fn [entry]                    ;; called on each improvement with the history entry map
              (printf "t=%.2fs score=%s\n" (/ (:runtime-ms entry) 1000.0) (:score entry)))
 :on-step   (fn [state] ...)               ;; called after each search step (use sparingly on fast loops!)
 :on-stop   (fn [state] ...)}              ;; called when the search stops with the final result map
```

---

## API Reference Summary

### Core Functions (`mister-rogers.core`)

* [`optimize`](#your-first-optimization-problem) — `(mr/optimize problem opts)` runs a search to completion, disposes resources, and returns the result map (with `:solution`, `:score`, `:history`, and stats).
* [`optimize-async`](#interactive--async-optimization-at-the-repl) — `(mr/optimize-async problem opts)` starts a search in the background and returns a non-blocking `IDeref` / `IRef` / `Closeable` handle (`@run` gives the live result map).
* [`stop!`](#interactive--async-optimization-at-the-repl) — `(mr/stop! run)` cooperatively stops an async search, disposes resources, and returns the final result map.
* [`await`](#interactive--async-optimization-at-the-repl) — `(mr/await run)` blocks until an async search finishes and returns the final result map.
* [`compare-strategies`](#comparing-strategies-side-by-side-mrcompare-strategies) — `(mr/compare-strategies problem opts)` benchmarks multiple strategies across multiple runs.

### Problem Map Keys

* `:goal` — `:minimize` or `:maximize` (required).
* `:init` — `(fn [] ...)` generating a starting solution, or a fixed starting solution value (required).
* `:score` — `(fn [sol] ...)` returning a number or `{:value number, ...}` (required).
* `:score-delta` — `(fn [move sol cur-eval] ...)` optional incremental evaluator.
* `:hard-constraints` — seq of `{:name kw, :check (fn [sol] ...), :check-delta ...}`.
* `:soft-constraints` — seq of `{:name kw, :penalty (fn [sol] ...), :penalty-delta ...}`.

### Search Options (`opts`)

* `:strategy` — `:random-descent` (default), `:steepest-descent`, `:parallel-tempering`, `:simulated-annealing`, `:metropolis`, `:tabu`, `:vnd`, `:vns`, `:piped`, `:random-search`, or `:exhaustive`.
* `:neighborhood` — built-in or custom neighborhood map (inherited by stages in `:piped` / `:vns`).
* `:neighborhoods` — vector of neighborhoods (for `:vnd`).
* `:shaking`, `:local-search` — shaking neighborhoods and nested search opts (for `:vns`).
* `:stages` — vector of nested search opts (for `:piped`).
* `:replicas`, `:min-temp`, `:max-temp`, `:temp`, `:cooling` — temperature options for `:parallel-tempering`, `:simulated-annealing`, `:metropolis` (temperatures auto-calibrate when omitted).
* `:tabu-size` (int or `[min max]`), `:tabu` (1-arity fn, 2-arity fn, `{:record :check}`, or `{:init :tabu? :register}`), `:first-improvement?` — options for `:tabu`.
* `:stop` — map of `:max-runtime`, `:max-time-without-improvement`, `:max-steps`, `:max-steps-without-improvement`, `:min-delta`, `:target-score` (bare numbers for time criteria default to seconds).
* `:history?` — boolean (default `true`).
* `:progress?`, `:on-start`, `:on-best`, `:on-step`, `:on-stop` — observers.

### Built-in Neighborhoods (`mister-rogers.neighborhood`)

* Permutations / vectors: `n/swap`, `n/two-opt`, `n/two-opt-circular`, `n/insert`.
* Subsets: `(n/subset-swap domain)`, `(n/subset-perturbation domain {:min-size ... :max-size ...})`.
* Assignments (maps or vectors): `(n/single-assign domain-or-fn)`, `n/pair-swap`.
* Combinators & helpers: `(n/combine coll-or-weighted-map)`, `(n/combine-uniform coll)`, `(n/move-type move)`.

### Thread-Safe Random Utilities (`mister-rogers.random`)

* `ThreadLocalRandom`-backed equivalents of `clojure.data.generators` (`uniform`, `double`, `rand-nth`, `shuffle`, `weighted`, etc.) safe for multi-threaded strategies like `:parallel-tempering`.

---

## Acknowledgements

Mister Rogers is built on top of the [JAMES](https://www.jamesframework.org/) (*JAva MEtaheuristics Search*) framework created by Herman De Beukelaer and Ghent University.

## License

Copyright © 2018–2026 Mark Engelberg

Distributed under the Eclipse Public License either version 1.0 or (at
your option) any later version.
