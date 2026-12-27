(ns run-demos
  "Convenience runner that executes all five Mister Rogers example demos."
  (:require [traveling-salesman :as tsp]
            [core-subset :as cs]
            [keyboard-layout :as kb]
            [conference-timetabling :as conf]
            [max-clique :as mc]))

(defn -main [& _args]
  (println "=== 1. TSP2 (48 cities, 1s per run x 2 runs) ===")
  (doseq [[k v] (tsp/demo "examples/data/TSP2.txt" 1)]
    (println (format "  %-6s best=%.2f  mean=%.2f"
                     (name k) (double (:best-score v)) (double (:mean-score v)))))

  (println "\n=== 2. Core Subset Nearest-Neighbor (20 of 500 accessions, 1.5s) ===")
  (let [r (cs/demo 20 1.5)]
    (println (format "  score=%.5f  steps=%d  calibrated-temps=%s"
                     (double (:score r)) (:steps r) (pr-str (:calibrated-temps r)))))

  (println "\n=== 3. Keyboard Layout QAP (30 keys, 1s per run x 2 runs) ===")
  (let [r (kb/demo 1)]
    (println (format "  qwerty=%.1f  dvorak=%.1f  colemak=%.1f  robust-tabu=%.1f  parallel-tempering=%.1f"
                     (double (:qwerty-score r)) (double (:dvorak-score r)) (double (:colemak-score r))
                     (double (:tabu-score r)) (double (:pt-score r))))
    (println "  Best layout:")
    (doseq [row (:best-layout r)]
      (println "   " row)))

  (println "\n=== 4. Conference Timetabling (20 talks, hard+soft constraints, 1s) ===")
  (let [r (conf/demo 1)]
    (println (format "  score=%s  penalties=%s  runtime=%dms  steps=%d"
                     (pr-str (:score r)) (pr-str (:penalties r)) (:runtime-ms r) (:steps r))))

  (println "\n=== 5. Max Clique (clique-125, 1s per run x 2 runs) ===")
  (doseq [[k v] (mc/demo "examples/data/clique-125.txt" 1)]
    (println (format "  %-6s best=%s  mean=%.2f"
                     (name k) (pr-str (:best-score v)) (double (:mean-score v))))))
