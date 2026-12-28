# Mister Rogers Demos & Case Studies

This guide walks through the five runnable examples in [`examples/`](examples/). Together, they showcase problems where **local neighborhood search** shines — including nonlinear floating-point objectives, quadratic assignment, large graphs, and soft-constraint scheduling problems that exact SAT/CP solvers (like [Rolling Stones](https://github.com/Engelberg/rolling-stones)) either cannot model naturally or cannot scale to.

### Running the Demos

Run all five demos together from the project root:

```bash
lein run -m run-demos
```

Or load any individual namespace at the REPL (`lein repl`) and call its `(demo)` function.

---

## 1. Traveling Salesman Problem (`examples/traveling_salesman.clj`)

### Problem Statement
Given $n$ cities and the pairwise distances between them, find the shortest cyclic tour that visits every city exactly once and returns to the starting city.

**Why neighborhood search shines:** While exact SAT/CP/MIP solvers can prove optimality on small instances, subtour-elimination constraints blow up as $n$ grows. Local neighborhood search produces strong, continuously improving tours within milliseconds even on hundreds of cities (`TSP3.txt` has 120 cities; `TSP4.txt` has 561 cities).

### What the Data Looks Like
The datasets in `examples/data/TSP1.txt` through `TSP4.txt` store `n` followed by the lower triangle of the symmetric distance matrix:

```
48
593 409 258 ...
```

`read-tsp-file` parses this into `{:n 48, :distances <double[][]>}` — a full symmetric primitive `double[][]` matrix for fast $O(1)$ lookups.

### What the Problem Looks Like
* **Solution representation**: A vector permutation of `(range n)`, e.g. `[3 1 4 0 2]`, representing the visit order.
* **`:init`**: `(fn [] (rng/shuffle (range n)))` — a random tour.
* **`:score`**: Sums the `n` consecutive edge distances around the closed loop in $O(n)$ time.
* **`:score-delta`**: Reversing a subtour with 2-opt removes only **2 edges** (`before->first` and `last->after`) and adds **2 new edges** (`before->last` and `first->after`), updating the tour length in **$O(1)$ time**! Notice it returns `nil` for any move type other than `:two-opt-circular`, so Mister Rogers automatically falls back to full `:score` if you mix in `n/swap` or `n/insert` (e.g. in `:vnd`):

```clojure
(defn make-tsp-problem [data]
  {:goal        :minimize
   :init        (tsp-init data)
   :score       (tsp-score data)
   :score-delta (tsp-score-delta data)})
```

### Well-Suited Neighborhoods & Strategies
* **Neighborhood**: `n/two-opt-circular` — reverses any segment `i..j` (wrapping around the end of the tour when `i > j`), which directly untangles crossing edges in a tour.
* **Strategies**:
  * `:simulated-annealing` (with auto-calibrated temperatures) excels on single-core 2-opt TSP because gradual cooling lets the tour untangle global structure early and refine local edges late.
  * `:parallel-tempering` and `:piped` (Parallel Tempering → `:steepest-descent` polish) scale across cores on larger instances (`TSP3`, `TSP4`).

### The Final Call & Observed Results

```clojure
(mr/compare-strategies
 prob
 {:neighborhood n/two-opt-circular
  :strategies   {:rd    {:strategy :random-descent}
                 :sa    {:strategy :simulated-annealing}
                 :pt    {:strategy :parallel-tempering :replicas 8}
                 :piped {:strategy :piped
                         :stages   [{:strategy :parallel-tempering
                                     :replicas 8
                                     :stop     {:max-runtime (* 0.8 seconds)}}
                                    {:strategy :steepest-descent}]}}
  :stop         {:max-runtime seconds}
  :runs         2})
```

Observed on `TSP2.txt` (48 cities, 1 second per run):
```
rd     best=5195.00  mean=5264.50
sa     best=5046.00  mean=5059.00   ;; 5046 is the known global optimum!
pt     best=5160.00  mean=5249.50
piped  best=5196.00  mean=5274.50
```

---

## 2. Core Subset Selection (`examples/core_subset.clj`)

### Problem Statement
Given a collection of 275 plant accessions (germplasm bank) and a matrix of genetic distances between every pair, select a fixed-size "core subset" of $k = 20$ accessions that **maximizes genetic diversity** — specifically, maximizing the **average distance from each selected accession to its nearest selected neighbor**.

**Why neighborhood search shines:** The objective is a *nonlinear, floating-point min-over-pairs* statistic across $\binom{275}{20} \approx 1.24 \times 10^{30}$ subsets. Expressing "average distance to nearest neighbor in a variable subset" in Boolean SAT or linear integer constraints is completely impractical.

### What the Data Looks Like
`examples/data/coresubset.csv` is a 275 × 275 CSV file with accession names on the header row and floating-point genetic distances (`0.0` to `1.0`) in the body. `read-csv-data` parses it into `{:names [...], :n 275, :ids [0 1 ... 274], :dist <double[][]>}`.

### What the Problem Looks Like
* **Solution representation**: A Clojure set of $k$ selected integer IDs, e.g. `#{4 19 87 ...}`.
* **`:init`**: `(fn [] (set (rng/sample subset-size (:ids data))))`.
* **Stateful `:score` & `:score-delta`**: Recomputing every item's nearest neighbor from scratch takes $O(k^2)$. By returning a **rich evaluation map** `{:value avg, :nearest {id {:closest c :dist d}}, :sum sum}`, `:score-delta` runs in $O(k(1 + r))$ time (typically $O(k)$, where $r$ is the number of retained items whose old nearest neighbor was the removed item) by only:
  1. Remove the dropped item's entry.
  2. Recompute the nearest neighbor for the newly added item and for the few retained items whose old nearest neighbor happened to be the dropped item.
  3. Check if any other retained item is closer to the newly added item than to its previous nearest neighbor.

```clojure
(defn make-core-subset-problem [data subset-size]
  {:goal        :maximize
   :init        (fn [] (set (rng/sample subset-size (:ids data))))
   :score       (nearest-entry-score data)
   :score-delta (nearest-entry-score-delta data)})
```

### Well-Suited Neighborhoods & Strategies
* **Neighborhood**: `(n/subset-swap (:ids data))` — automatically preserves the fixed subset size $k$ by swapping one selected item out and one unselected item in (`->SubsetSwap {:add ... :remove ...}`).
* **Strategy**: `:parallel-tempering` with auto-calibrated temperatures — nearest-neighbor diversity has many rugged local optima, and because deltas are tiny (`~0.001`), manual temperature guessing is tedious; auto-calibration immediately finds the right `1e-5`–`1e-2` temperature band.

### The Final Call & Observed Results

```clojure
(mr/optimize prob
             {:strategy     :parallel-tempering
              :neighborhood (n/subset-swap (:ids data))
              :replicas     8
              :stop         {:max-runtime 1.5}})
```

Observed on `coresubset.csv` (20 of 275 accessions, 1.5 seconds):
```
score=0.52630  steps=108  calibrated-temps={:min-temp 2.998E-5, :max-temp 0.0300}
```

---

## 3. Custom Ergonomic Keyboard Layout — QAP (`examples/keyboard_layout.clj`)

### Problem Statement
Place 30 characters (`a`–`z` plus `; , . /`) onto a 3 × 10 keyboard grid to **minimize total typing effort**, combining:
* **Unigram effort**: frequent letters should sit on low-effort home-row keys.
* **Bigram travel effort**: frequent consecutive letter pairs should alternate hands or sit close together, minimizing awkward same-hand stretches.

Mathematically, this is the **Quadratic Assignment Problem (QAP)**: minimizing $\sum_s u_{\pi(s)} e_s + \sum_{s_1 < s_2} f_{\pi(s_1),\pi(s_2)} d_{s_1, s_2}$.

**Why neighborhood search shines:** QAP is one of the hardest classic NP-hard optimization problems in existence. Exact solvers (SAT, CP, MIP) typically hit a wall around $n \approx 20\text{–}25$ due to quadratic cross-terms. Local search with $O(n)$ swap deltas handles $n = 30$ (and $n = 100+$) in about a second.

### What the Data Looks Like
`build-qap-data` analyzes a sample English text corpus to build four lookup tables:
* `:effort` — 30-element `double[]` of per-slot finger effort (lowest on home row `0.8–1.0`, highest in corners `3.0–3.2`).
* `:unigram` — 30-element `double[]` counting how many times each character appears in the corpus.
* `:flow` — 30 × 30 symmetric `double[][]` counting consecutive distinct character pairs (bigrams): whenever `c1` is immediately followed by `c2` (with `c1 != c2`), both `flow[c1][c2]` and `flow[c2][c1]` are incremented by `1.0`.
* `:dist` — 30 × 30 `double[][]` giving a finger-aware ergonomic transition cost between any two slots `s1` and `s2` on the 3 × 10 grid (mapping columns `0..9` to the 8 fingers `[0 1 2 3 3  4 4 5 6 7]`). Just like real layout analyzers (Carpalx, Colemak, Oxeylyzer), **same-finger bigrams (SFBs)** carry the steepest penalty, **scissors** (same hand, 2 rows apart) carry an awkward penalty, while **hand alternation** and **same-hand different-finger rolls** are cheap:

```clojure
(def col->finger [0 1 2 3 3  4 4 5 6 7])

(defn slot-pair-cost ^double [^long s1 ^long s2]
  (let [r1 (quot s1 10) c1 (rem s1 10) hand1 (< c1 5) f1 (long (col->finger c1))
        r2 (quot s2 10) c2 (rem s2 10) hand2 (< c2 5) f2 (long (col->finger c2))
        row-diff (Math/abs (- r1 r2))]
    (cond
      (not= hand1 hand2) 0.5                                    ;; opposite hands (alternation)
      (== f1 f2)         (+ 4.0 (* 2.0 (Math/sqrt (+ (* row-diff row-diff)
                                                     (* (- c1 c2) (- c1 c2)))))) ;; same-finger bigram!
      (== row-diff 2)    3.0                                    ;; same-hand scissor
      :else              (+ 0.8 (* 0.5 row-diff)))))            ;; same-hand different-finger roll
```

### What the Problem Looks Like
* **Solution representation**: A 30-element vector where `(layout slot)` is the key index assigned to `slot`.
* **`:init`**: `(fn [] (rng/shuffle (range 30)))`.
* **`:score`**: Sums unigram effort plus every unordered pair of slots' bigram cost — conceptually:
  ```clojure
  (+ (reduce + (for [s (range 30)]
                 (* (unigram (layout s)) (effort s))))
     (reduce + (for [s1 (range 30)
                     s2 (range (inc s1) 30)]
                 (* (flow (layout s1) (layout s2))
                    (dist s1 s2)))))
  ```
  (Implemented with primitive `loop`/`recur` and `double[][]` arrays in `examples/keyboard_layout.clj` for speed.)
* **`:score-delta`**: Swapping the keys in slots `i` and `j` only changes the unigram costs of `i` and `j` and the bigram terms involving slot `i` or slot `j` paired with every other slot `s` — reducing evaluation from $O(n^2)$ to **$O(n)$**:
  ```clojure
  ;; For each slot s != i, j (where ki = (layout i), kj = (layout j), ks = (layout s)):
  ;;   old term: flow[ki][ks] * dist[i][s] + flow[kj][ks] * dist[j][s]
  ;;   new term: flow[ki][ks] * dist[j][s] + flow[kj][ks] * dist[i][s]
  ```

### Well-Suited Neighborhoods & Strategies
* **Neighborhood**: `n/swap` (435 possible swaps per step — small enough to scan exhaustively at every step!).
* **Strategies**:
  * **Robust Tabu Search** (Taillard's classic QAP algorithm): uses `:tabu-size [8 14]` (randomized tenure to prevent cycling) and the fast directed `{:record :check}` format — forbidding moving a displaced key back into its previous slot *without* calling `apply-move` on all 435 candidate swaps!
  * **`:parallel-tempering`** provides a strong multi-core comparison baseline.

### The Final Call & Observed Results

```clojure
(mr/compare-strategies
 prob
 {:neighborhood n/swap
  :strategies
  {:tabu-robust {:strategy  :tabu
                 :tabu-size [8 14]
                 :tabu      {:record (fn [{:keys [i j]} prev] [[(prev i) i] [(prev j) j]])
                             :check  (fn [{:keys [i j]} cur]  [[(cur i) j]  [(cur j) i]])}}
   :pt          {:strategy :parallel-tempering
                 :replicas 8}}
  :stop {:max-runtime 1}
  :runs 2})
```

Observed results (1 second per run):
```
qwerty=930.1  dvorak=717.1  colemak=697.5  robust-tabu=613.0  parallel-tempering=628.5
Best layout:
  / s f y q v d e p w
  l r i n m g t o a c
  . x k h ; j b z u ,
```
With finger-aware SFB/scissor scoring, Dvorak (`717.1`) and Colemak (`697.5`) immediately beat QWERTY (`930.1`) by ~23–25% (reflecting QWERTY's notorious same-finger bigrams), and Mister Rogers's Robust Tabu Search pushes another ~12% further down to `613.0` in 1 second — placing top English bigrams like `th`, `er`, `an`, `on`, `ti`, `es`, `or` across alternating hands (`l r i n` + `s h` on the left, `t o a` + `e d` on the right) and rolling pairs like `in` and `de` onto adjacent different fingers!

---

## 4. Conference Timetabling (`examples/conference_timetabling.clj`)

### Problem Statement
Schedule 20 conference talks into 4 rooms (`:hall-a` cap 120, `:hall-b` cap 80, `:room-c` cap 50, `:room-d` cap 30) across 6 time slots (`:t1`–`:t6`), subject to:
* **Hard constraints** (must never be violated):
  * `:no-room-double-booking` — no two talks in the same room at the same time.
  * `:speaker-availability` — speakers cannot be scheduled in their unavailable time slots.
* **Soft constraints** (minimize total penalty):
  * `:same-track-conflict` — `+50` per pair of same-track talks scheduled concurrently.
  * `:room-capacity-overflow` — `+2` per attendee exceeding room capacity.
  * `:speaker-time-preference` — `+10` if a talk is outside its speaker's preferred time window.

**Why neighborhood search shines:** Real-world scheduling is dominated by layered soft preferences that change frequently as stakeholders negotiate weights. With Mister Rogers, each rule is an isolated Clojure function, and `:penalties` immediately breaks down which preferences were satisfied vs. compromised.

### What the Data Looks Like
Maps and vectors of plain Clojure data: `rooms` (`{:hall-a 120 ...}`), `all-slots` (24 `[room time]` pairs), and `talks` (20 maps with `:id`, `:track`, `:attendance`, `:unavailable`, `:preferred`).

### What the Problem Looks Like
* **Solution representation**: A map `{talk-id [room time]}`.
* **`:init`**: `valid-initial-schedule` — greedily assigns each talk to a random unused, available slot so the search starts strictly inside the hard-constraint feasible region.
* **`:score`**: `(fn [_sched] 0)` — the objective is driven purely by `:soft-constraints`.

```clojure
(def conference-problem
  {:goal  :minimize
   :init  valid-initial-schedule
   :score (fn [_sched] 0)
   :hard-constraints
   [{:name :no-room-double-booking :check no-double-booking?}
    {:name :speaker-availability   :check speakers-available?}]
   :soft-constraints
   [{:name :same-track-conflict     :penalty track-conflict-penalty}
    {:name :room-capacity-overflow  :penalty room-overflow-penalty}
    {:name :speaker-time-preference :penalty time-preference-penalty}]})
```

### Well-Suited Neighborhoods & Strategies
* **Neighborhood**: `(n/combine [(n/single-assign all-slots) n/pair-swap])` — `single-assign` moves a talk into one of the 4 empty slots, while `pair-swap` swaps two talks' slots directly (essential because hard constraints block moving a talk onto an occupied slot!). Because Tabu enumerates all combined moves, an unweighted combination is all that's needed.
* **Strategy**: `:tabu` with directed `{:record :check}` dispatching on `(n/move-type move)` (`:assign` vs. `:pair-swap`), preventing recently moved talks from bouncing right back into their previous slots.

### The Final Call & Observed Results

```clojure
(mr/optimize conference-problem
             {:strategy     :tabu
              :neighborhood (n/combine [(n/single-assign all-slots) n/pair-swap])
              :tabu-size    [6 12]
              :tabu         {:record (fn [move prev]
                                       (case (n/move-type move)
                                         :assign    [[(:k move) (prev (:k move))]]
                                         :pair-swap [[(:k1 move) (prev (:k1 move))]
                                                     [(:k2 move) (prev (:k2 move))]]))
                             :check  (fn [move cur]
                                       (case (n/move-type move)
                                         :assign    [[(:k move) (:val move)]]
                                         :pair-swap [[(:k1 move) (cur (:k2 move))]
                                                     [(:k2 move) (cur (:k1 move))]]))}
              :stop         {:max-runtime 1}})
```

Observed results (1 second):
```
score=120  penalties={:same-track-conflict 0, :room-capacity-overflow 40, :speaker-time-preference 80}  runtime=1001ms  steps=81
```
All hard constraints satisfied, zero same-track conflicts, and an exact breakdown of the remaining soft trade-offs.

---

## 5. Maximum Clique (`examples/max_clique.clj`)

### Problem Statement
Given an undirected graph $G = (V, E)$, find the largest subset of vertices $C \subseteq V$ such that every pair of vertices in $C$ is connected by an edge (a **clique**).

**Why neighborhood search shines:** On dense graphs with 125 to 700 vertices (`examples/data/clique-125.txt` is the classic DIMACS `C125.9` benchmark with 6,963 edges and known max clique `34`; `clique-500.txt` and `clique-700.txt` are even larger), proving optimality with exact solvers is famously hard, whereas local search finds optimal or near-optimal cliques in ~1 second.

### What the Data Looks Like
Each `examples/data/clique-*.txt` file lists undirected edges `u v` (one per line). `read-graph` builds `{:adj {v #{neighbors...}}, :vertices [...]}`.

### What the Problem Looks Like
* **Solution representation**: A Clojure set of vertices `#{v1 v2 ...}`.
* **`:init`**: A random single-vertex clique `#{(rng/rand-nth vertices)}`.
* **`:score` & `:score-delta`**: `count`, with $O(1)$ delta (`inc` on `:subset-add`, `dec` on `:subset-remove`, unchanged on `:subset-swap`).
* **Hard constraint with $O(|C|)$ `:check-delta`**: Checking clique validity from scratch takes $O(|C|^2)$, but given a valid clique `cur-sol`:
  * `:subset-remove` is **always** valid in $O(1)$!
  * `:subset-add` only checks that `add` is adjacent to every vertex in `cur-sol` ($O(|C|)$).
  * `:subset-swap` only checks that `add` is adjacent to every vertex in `cur-sol` except `remove` ($O(|C|)$).

### Well-Suited Neighborhoods & Strategies
* **Neighborhood**: `(n/subset-perturbation (:vertices graph) {:min-size 1})` — allows growing (`:subset-add`), shrinking to escape a maximal clique (`:subset-remove`), and plateau-walking across equal-sized cliques (`:subset-swap`).
* **Strategies**: Simple `:random-descent` gets trapped on maximal cliques of size ~25–27 because it refuses to shrink or swap sideways. `:simulated-annealing` and `:parallel-tempering` accept temporary 1-vertex removals to jump into much larger cliques!

### The Final Call & Observed Results

```clojure
(mr/compare-strategies
 prob
 {:neighborhood (n/subset-perturbation (:vertices graph) {:min-size 1})
  :strategies   {:rd {:strategy :random-descent}
                 :sa {:strategy :simulated-annealing}
                 :pt {:strategy :parallel-tempering :replicas 8}}
  :stop         {:max-runtime 1}
  :runs         2})
```

Observed on `clique-125.txt` (1 second per run):
```
rd     best=26  mean=25.50
sa     best=34  mean=34.00   ;; exact DIMACS C125.9 global optimum!
pt     best=34  mean=34.00   ;; exact DIMACS C125.9 global optimum!
```
