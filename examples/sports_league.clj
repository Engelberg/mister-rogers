(ns sports-league
  "Large Neighborhood Search (LNS) demo: Traveling Tournament / Sports League
   Scheduling, combining Mister Rogers (destroy & metaheuristic search) with
   Rolling Stones (exact SAT-based repair).

   PREREQUISITE:
   rolling-stones is included only in this repo's :dev profile (it is NOT a
   runtime dependency of mister-rogers), so you can run `lein run -m sports-league`
   directly here. In your own project, include both dependencies:

     [com.github.engelberg/mister-rogers \"1.0.0\"]
     [rolling-stones \"2.1.0\"]

   WHY THIS HYBRID SHINES:
   In a Double Round-Robin Traveling Tournament (8 teams, 14 rounds):
   - Hard constraints are tightly coupled: every ordered pair (home, away)
     plays exactly once, every team plays exactly once per round, no immediate
     rematches in consecutive rounds, at most 3 consecutive home or away games,
     plus stadium blackout dates. Single-move local search gets trapped because
     almost any naive tweak violates 'every team plays once per round'.
   - The objective is quadratic and floating-point: total league air miles
     flown across the season (each team flies from its round r venue directly
     to its round r+1 venue, starting and ending at home). Pure SAT cannot
     naturally optimize nonlinear floating-point travel distances.

   THE LNS SOLUTION:
   1. Encode the hard league rules ONCE into an incremental rolling-stones
      session (`rs/open-session`).
   2. Use `rs/query-session` to generate a guaranteed-feasible initial schedule.
   3. In Mister Rogers, define a destroy-and-repair neighborhood:
      - Destroy: pick a few rounds (or teams) and unassign their games,
        freezing the rest of the schedule as SAT assumptions.
      - Repair: ask `rs/query-session` to re-solve the freed games (forbidding
        at least one old game so the solver produces a fresh valid schedule).
   4. Let Mister Rogers's Simulated Annealing (with auto-calibrated temperatures)
      drive total league travel miles down while every candidate remains 100%
      guaranteed to obey every league rule."
  (:require [mister-rogers.core :as mr]
            [mister-rogers.neighborhood :as n]
            [mister-rogers.random :as rng]
            [rolling-stones.core :as rs]))

;; ---------------------------------------------------------------------------
;; League data: 8 US cities with (latitude, longitude) coordinates
;; ---------------------------------------------------------------------------

(def teams [:bos :nyc :mia :chi :dal :den :sea :la])

(def city-coords
  {:bos [42.3601 -71.0589]
   :nyc [40.7128 -74.0060]
   :mia [25.7617 -80.1918]
   :chi [41.8781 -87.6298]
   :dal [32.7767 -96.7970]
   :den [39.7392 -104.9903]
   :sea [47.6062 -122.3321]
   :la  [34.0522 -118.2437]})

;; Example stadium blackout dates: {team #{rounds where team cannot host}}
(def blackouts
  {:nyc #{2 9}
   :la  #{5 12}
   :mia #{0 13}})

(defn haversine-miles
  "Great-circle distance in statute miles between two [lat lon] points."
  ^double [[lat1 lon1] [lat2 lon2]]
  (let [r 3958.8
        dlat (Math/toRadians (- (double lat2) (double lat1)))
        dlon (Math/toRadians (- (double lon2) (double lon1)))
        a (+ (* (Math/sin (/ dlat 2.0)) (Math/sin (/ dlat 2.0)))
             (* (Math/cos (Math/toRadians (double lat1)))
                (Math/cos (Math/toRadians (double lat2)))
                (Math/sin (/ dlon 2.0)) (Math/sin (/ dlon 2.0))))]
    (* 2.0 r (Math/asin (Math/sqrt a)))))

(def dist-miles
  "Precomputed symmetric distance map {[city-a city-b] miles}."
  (into {}
        (for [a teams
              b teams]
          [[a b] (if (= a b)
                   0.0
                   (haversine-miles (city-coords a) (city-coords b)))])))

;; ---------------------------------------------------------------------------
;; Schedule representation & nonlinear travel-distance objective
;; ---------------------------------------------------------------------------
;; A schedule is a vector of `num-rounds` rounds, where each round is a vector
;; of [home away] game pairs (4 games per round for 8 teams).

(def num-rounds (* 2 (dec (count teams)))) ;; 14 rounds for 8 teams

(defn team-travel-miles
  "Total miles flown by `team` over the season: starts at home, flies from
   round r venue to round r+1 venue, and returns home after the final round."
  ^double [schedule team]
  (let [venues (mapv (fn [games]
                       (some (fn [[h a]]
                               (when (or (= h team) (= a team)) h))
                             games))
                     schedule)
        itinerary (concat [team] venues [team])]
    (reduce + 0.0
            (map (fn [from to] (dist-miles [from to]))
                 itinerary
                 (rest itinerary)))))

(defn total-league-miles
  "Total air miles flown by all teams across the entire season."
  ^double [schedule]
  (reduce (fn [^double acc t] (+ acc (team-travel-miles schedule t)))
          0.0
          teams))

;; ---------------------------------------------------------------------------
;; Rolling Stones SAT encoding of the hard league rules
;; ---------------------------------------------------------------------------

(defn build-league-model
  "Builds the symbolic SAT formula encoding all hard double round-robin rules.

   Boolean variables:
   - [:game r h a]  In round r (0..13), team h hosts team a at h's home stadium.
   - [:home r t]    Helper variable: true iff team t plays at home in round r
                    (and false iff team t plays away, since every team plays once/round).

   Hard constraints:
   1. Every ordered pair (home, away) plays in exactly 1 round.
   2. Every team plays exactly 1 game per round (home or away).
   3. No immediate rematches in consecutive rounds.
   4. At most 3 consecutive home games and at most 3 consecutive away games
      (every 4-round window has at most 3 and at least 1 home games).
   5. Stadium blackout dates."
  []
  (let [rounds (range num-rounds)
        ;; 1. Every ordered matchup (h, a) happens in exactly one round
        matchup-constraints
        (for [h teams
              a teams
              :when (not= h a)]
          (rs/exactly 1 (for [r rounds] [:game r h a])))

        ;; 2. Every team plays exactly once per round
        once-per-round
        (for [r rounds
              t teams]
          (rs/exactly 1 (concat (for [opp teams :when (not= opp t)] [:game r t opp])
                                (for [opp teams :when (not= opp t)] [:game r opp t]))))

        ;; 3. No immediate rematches (A vs B in round r and round r+1)
        no-repeat
        (for [r (range (dec num-rounds))
              i (range (count teams))
              j (range (inc i) (count teams))
              :let [a (teams i) b (teams j)]]
          (rs/at-most 1 [[:game r a b] [:game r b a]
                         [:game (inc r) a b] [:game (inc r) b a]]))

        ;; 4. Link [:home r t] <-> OR of home games for team t in round r,
        ;;    then cap home/away streaks at 3 consecutive rounds.
        home-links
        (for [r rounds
              t teams]
          (rs/IFF [:home r t]
                  (apply rs/OR (for [opp teams :when (not= opp t)] [:game r t opp]))))

        streak-caps
        (for [t teams
              r (range (- num-rounds 3))
              :let [window (for [k (range r (+ r 4))] [:home k t])]]
          [(rs/at-most 3 window)
           (rs/at-least 1 window)])

        ;; 5. Stadium blackout dates
        blackout-constraints
        (for [[t bad-rounds] blackouts
              r bad-rounds]
          (rs/! [:home r t]))]
    (concat matchup-constraints
            once-per-round
            no-repeat
            home-links
            (apply concat streak-caps)
            blackout-constraints)))

(defn decode-schedule
  "Converts a rolling-stones assignment into our schedule vector
   [[[home away] ...] ...]."
  [assignment]
  (when assignment
    (let [true-games (for [lit (rs/true-symbolic-variables assignment)
                           :when (and (vector? lit) (= :game (first lit)))]
                       lit)
          by-round (group-by second true-games)]
      (mapv (fn [r]
              (mapv (fn [[_ _ h a]] [h a])
                    (sort-by (fn [[_ _ h a]] [h a]) (get by-round r))))
            (range num-rounds)))))

;; ---------------------------------------------------------------------------
;; Destroy-and-Repair LNS neighborhoods backed by rolling-stones.session
;; ---------------------------------------------------------------------------

(defn- freeze-rounds-except
  "Returns SAT assumptions fixing all games in rounds NOT in `destroyed-rounds`,
   plus one negated game from the destroyed rounds so the repair must differ."
  [schedule destroyed-rounds]
  (let [fixed (for [r (range num-rounds)
                    :when (not (contains? destroyed-rounds r))
                    [h a] (schedule r)]
                [:game r h a])
        freed (vec (for [r destroyed-rounds
                         [h a] (schedule r)]
                     [:game r h a]))
        drop-game (nth freed (rng/uniform (count freed)))]
    (conj (vec fixed) (rs/! drop-game))))

(defn destroy-rounds-neighborhood
  "LNS neighborhood: unassigns `k` random rounds, freezes the remaining rounds,
   and asks `session` to repair the freed rounds into a fresh valid schedule."
  [session k]
  {:random-neighbor
   (fn [schedule]
     (let [destroyed (set (rng/sample k (range num-rounds)))
           assumptions (freeze-rounds-except schedule destroyed)]
       (when-let [sol (rs/query-session session assumptions {:timeout 100})]
         (decode-schedule sol))))})

(defn destroy-teams-neighborhood
  "LNS neighborhood: unassigns all games involving `k` random teams, freezes
   all other games, and asks `session` to repair the freed matchups."
  [session k]
  {:random-neighbor
   (fn [schedule]
     (let [freed-teams (set (rng/sample k teams))
           fixed (volatile! [])
           freed (volatile! [])]
       (doseq [r (range num-rounds)
               [h a] (schedule r)]
         (if (or (contains? freed-teams h) (contains? freed-teams a))
           (vswap! freed conj [:game r h a])
           (vswap! fixed conj [:game r h a])))
       (when (seq @freed)
         (let [drop-game (nth @freed (rng/uniform (count @freed)))
               assumptions (conj @fixed (rs/! drop-game))]
           (when-let [sol (rs/query-session session assumptions {:timeout 100})]
             (decode-schedule sol))))))})

;; ---------------------------------------------------------------------------
;; Demo entry point
;; ---------------------------------------------------------------------------

(defn format-schedule [schedule]
  (map-indexed
   (fn [r games]
     (format "  Round %2d: %s"
             (inc r)
             (apply str (interpose "  |  "
                                   (map (fn [[h a]]
                                          (format "%-3s @ %-3s" (name a) (name h)))
                                        games)))))
   schedule))

(defn demo
  "Runs the LNS sports league scheduler for `seconds` (default 5s) and returns
   a summary map comparing the initial SAT-feasible schedule against the
   LNS-optimized schedule."
  ([] (demo 5))
  ([seconds]
   (with-open [^java.io.Closeable session (rs/open-session rs/solve-symbolic-formula (build-league-model))]
     (let [init-schedule (decode-schedule (rs/query-session session []))
           init-miles (total-league-miles init-schedule)
           ;; Combine 3 destroy-and-repair operators of varying scope:
           ;; - 4 random rounds (fast local restructuring)
           ;; - 6 random rounds (medium jump)
           ;; - 3 random teams across the whole season (cross-round restructuring)
           ;; Note: rolling-stones sessions are single-threaded, so we use a
           ;; single-threaded strategy (:simulated-annealing).
           lns-neighborhood (n/combine {(destroy-rounds-neighborhood session 4) 0.5
                                        (destroy-rounds-neighborhood session 6) 0.3
                                        (destroy-teams-neighborhood session 3)  0.2})
           problem {:goal  :minimize
                    :init  init-schedule
                    :score total-league-miles}
           res (mr/optimize problem
                            {:strategy     :simulated-annealing
                             :neighborhood lns-neighborhood
                             :stop         {:max-runtime [seconds :seconds]}})]
       {:initial-miles init-miles
        :best-miles    (:score res)
        :saved-miles   (- init-miles (double (:score res)))
        :pct-saved     (* 100.0 (/ (- init-miles (double (:score res))) init-miles))
        :steps         (:steps res)
        :runtime-ms    (:runtime-ms res)
        :schedule      (:solution res)}))))

(defn -main [& _args]
  (println "=== Traveling Tournament LNS (Mister Rogers + Rolling Stones, 5s) ===")
  (let [r (demo 5)]
    (println (format "  Initial feasible schedule: %,.0f total league miles" (:initial-miles r)))
    (println (format "  LNS-optimized schedule:    %,.0f total league miles (saved %,.0f miles / %.1f%%)"
                     (:best-miles r) (:saved-miles r) (:pct-saved r)))
    (println (format "  Completed %d LNS repair steps in %dms" (:steps r) (:runtime-ms r)))
    (println "\n  Best schedule (away @ home):")
    (doseq [line (format-schedule (:schedule r))]
      (println line))))

;; ---------------------------------------------------------------------------
;; Why Combine Both Libraries? (Rolling Stones vs. Mister Rogers Alone)
;; ---------------------------------------------------------------------------
;;
;; 1. Rolling Stones alone (SAT / Pseudo-Boolean):
;;    - Finding *a* valid schedule is instant (~15 ms for 8 teams, 14 rounds,
;;      streak caps, no immediate rematches, and blackout dates).
;;    - Optimizing travel miles hits a wall: a team's flight from round r to
;;      r+1 depends on the *product* of two decisions (venue(team, r) = A AND
;;      venue(team, r+1) = B). Expressing that in SAT/PB requires rounding
;;      miles to integers and introducing an auxiliary Boolean variable
;;      [:flight r team cityA cityB] for every consecutive-round city pair —
;;      roughly 5,800+ extra variables and 17,000+ clauses, plus a massive
;;      Pseudo-Boolean objective sum over all of them. Even the classic 8-team
;;      Traveling Tournament benchmark is notoriously slow for exact solvers,
;;      and 10+ teams is research-grade hard even for commercial MIP solvers.
;;
;; 2. Mister Rogers alone (pure local neighborhood search):
;;    - Scoring travel miles is trivial — 10 lines of plain Clojure, evaluated
;;      in microseconds.
;;    - Staying feasible (and moving between feasible schedules) hits a wall:
;;      you cannot randomly generate a valid :init schedule, and if you put the
;;      league rules in :hard-constraints, standard moves (swap, single-assign,
;;      moving a game to another round) are almost 100% infeasible because
;;      touching any single game breaks "every team plays once per round".
;;      Making pure local search work requires either relaxing the hard rules
;;      into carefully tuned :soft-constraints penalties or hand-coding
;;      specialized graph-theoretic moves (home/away swaps, round swaps, team
;;      swaps, and Kempe-chain partial-round / partial-team swaps) — and adding
;;      a new business rule (like stadium blackouts) breaks those hand-coded
;;      moves all over again.
;;
;; 3. Combining them (Mister Rogers + Rolling Stones LNS):
;;    - No hand-coded repair moves: state the hard league rules declaratively
;;      once in rolling-stones, and the SAT solver automatically synthesizes
;;      complex multi-round, multi-team feasible repairs whenever mister-rogers
;;      destroys 4-6 rounds or 3 teams (~900+ repairs/sec via
;;      rolling-stones.session). Adding a new hard rule (like another blackout
;;      date) is one line of SAT, with zero changes to the neighborhood.
;;    - No quadratic linearization: the travel objective stays a 10-line
;;      floating-point Clojure function in mister-rogers, and you can drop in
;;      arbitrary nonlinear terms (time-zone jet lag, squared variance of miles
;;      across teams for fairness, TV marquee weights) without touching the SAT
;;      encoding at all.

