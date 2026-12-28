(ns conference-timetabling
  "Conference Timetabling with Hard and Soft Constraints.
   Assigns 20 talks to 4 rooms x 6 time slots (= 24 slots).
   Showcases:
   - :hard-constraints (no room double-booking, speaker availability)
   - :soft-constraints (same-track conflicts, room capacity overflow, preferred times)
   - :penalties breakdown map in results
   - Combining neighborhoods with n/combine (single-assign + pair-swap)
   - Directed attribute :tabu memory {:record :check}."
  (:require [mister-rogers.core :as mr]
            [mister-rogers.neighborhood :as n]
            [mister-rogers.random :as rng]))

(def rooms
  {:hall-a 120
   :hall-b 80
   :room-c 50
   :room-d 30})

(def time-slots [:t1 :t2 :t3 :t4 :t5 :t6])

(def all-slots
  (vec (for [r (keys rooms) t time-slots] [r t])))

(def talks
  (vec (for [i (range 20)]
         {:id           (keyword (str "talk-" i))
          :track        (nth [:systems :data :web :ai] (rem i 4))
          :attendance   (nth [110 95 75 60 45 25 85 40 100 55] (rem i 10))
          :unavailable  (if (zero? (rem i 5)) #{:t1} #{})
          :preferred    (if (even? i) #{:t2 :t3 :t4} #{:t3 :t4 :t5})})))

(def talk-by-id (into {} (map (juxt :id identity)) talks))

(defn valid-initial-schedule []
  ;; Greedily assign each talk to an available unused slot so :init starts valid
  (loop [ts (rng/shuffle talks)
         used #{}
         sched {}]
    (if (empty? ts)
      sched
      (let [{:keys [id unavailable]} (first ts)
            candidates (filterv (fn [[_ t :as slot]]
                                  (and (not (contains? used slot))
                                       (not (contains? unavailable t))))
                                all-slots)
            chosen (rng/rand-nth candidates)]
        (recur (rest ts) (conj used chosen) (assoc sched id chosen))))))

(defn no-double-booking? [sched]
  (= (count sched) (count (set (vals sched)))))

(defn speakers-available? [sched]
  (every? (fn [[tid [_ t]]]
            (not (contains? (:unavailable (talk-by-id tid)) t)))
          sched))

(defn track-conflict-penalty [sched]
  ;; +50 for every pair of talks on the same track scheduled at the same time
  (let [by-time-track (frequencies (map (fn [[tid [_ t]]] [t (:track (talk-by-id tid))]) sched))]
    (reduce (fn [acc cnt]
              (+ acc (* 50 (quot (* cnt (dec cnt)) 2))))
            0
            (vals by-time-track))))

(defn room-overflow-penalty [sched]
  ;; +2 per attendee exceeding room capacity
  (reduce (fn [acc [tid [r _]]]
            (let [overflow (- (:attendance (talk-by-id tid)) (rooms r))]
              (if (pos? overflow) (+ acc (* 2 overflow)) acc)))
          0
          sched))

(defn time-preference-penalty [sched]
  ;; +10 if a talk is outside its speaker's preferred time window
  (reduce (fn [acc [tid [_ t]]]
            (if (contains? (:preferred (talk-by-id tid)) t) acc (+ acc 10)))
          0
          sched))

(def conference-problem
  {:goal  :minimize
   :init  valid-initial-schedule
   :score (fn [_sched] 0) ;; driven purely by soft-constraint penalties
   :hard-constraints
   [{:name  :no-room-double-booking
     :check no-double-booking?}
    {:name  :speaker-availability
     :check speakers-available?}]
   :soft-constraints
   [{:name    :same-track-conflict
     :penalty track-conflict-penalty}
    {:name    :room-capacity-overflow
     :penalty room-overflow-penalty}
    {:name    :speaker-time-preference
     :penalty time-preference-penalty}]})

(defn demo
  "Schedules 20 conference talks with Tabu Search (combining single-assign and pair-swap).
   Note: all preferred times lie in :t2-:t5 (16 slots), so at least 4 talks must land in
   :t1/:t6 (minimum possible penalty >= 40)."
  ([] (demo 1.5))
  ([seconds]
   (let [nb (n/combine [(n/single-assign all-slots) n/pair-swap])]
     (mr/optimize conference-problem
                  {:strategy     :tabu
                   :neighborhood nb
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
                   :stop         {:max-runtime seconds}}))))
