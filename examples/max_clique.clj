(ns max-clique
  "Maximum Clique on large graphs (examples/data/clique-125/500/700.txt).
   Showcases:
   - Subset optimization with (n/subset-perturbation vertices)
   - Modeling clique validity via a hard constraint with O(|C|) :check-delta
   - Comparing strategies with mr/compare-strategies."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [mister-rogers.core :as mr]
            [mister-rogers.neighborhood :as n]
            [mister-rogers.random :as rng]))

(defn read-graph [filename]
  (with-open [r (io/reader filename)]
    (let [adj (reduce (fn [g line]
                        (let [trimmed (str/trim line)]
                          (if (str/blank? trimmed)
                            g
                            (let [[a b] (mapv #(Long/parseLong %) (str/split trimmed #"\s+"))]
                              (-> g
                                  (update a (fnil conj #{}) b)
                                  (update b (fnil conj #{}) a))))))
                      {}
                      (line-seq r))]
      {:adj adj
       :vertices (vec (sort (keys adj)))})))

(defn clique? [adj subset]
  (every? (fn [u]
            (let [nbrs (adj u)]
              (every? #(or (= u %) (contains? nbrs %)) subset)))
          subset))

(defn make-max-clique-problem [{:keys [adj vertices]}]
  {:goal        :maximize
   :init        (fn [] #{(rng/rand-nth vertices)})
   :score       count
   :score-delta (fn [move _sol cur-size]
                  (case (n/move-type move)
                    :subset-add    (inc cur-size)
                    :subset-remove (dec cur-size)
                    :subset-swap   cur-size
                    nil))
   :hard-constraints
   [{:name        :is-clique
     :check       (fn [s] (clique? adj s))
     :check-delta (fn [move cur-sol cur-valid?]
                    (if-not cur-valid?
                      (clique? adj (case (n/move-type move)
                                     :subset-add    (conj cur-sol (:add move))
                                     :subset-remove (disj cur-sol (:remove move))
                                     :subset-swap   (-> cur-sol (disj (:remove move)) (conj (:add move)))))
                      (case (n/move-type move)
                        :subset-remove true
                        :subset-add
                        (let [nbrs (adj (:add move))]
                          (every? #(contains? nbrs %) cur-sol))
                        :subset-swap
                        (let [add (:add move)
                              rem (:remove move)
                              nbrs (adj add)]
                          (every? #(or (= % rem) (contains? nbrs %)) cur-sol)))))}]})

(defn demo
  "Compares strategies on examples/data/clique-125.txt."
  ([] (demo "examples/data/clique-125.txt" 1.5))
  ([filename seconds]
   (let [graph (read-graph filename)
         prob (make-max-clique-problem graph)]
     (mr/compare-strategies
      prob
      {:neighborhood (n/subset-perturbation (:vertices graph) {:min-size 1})
       :strategies   {:rd {:strategy :random-descent}
                      :sa {:strategy :simulated-annealing}
                      :pt {:strategy :parallel-tempering :replicas 8}}
       :stop         {:max-runtime seconds}
       :runs         2}))))
