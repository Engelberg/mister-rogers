(ns core-subset
  "Core Subset Selection example (genetic / germplasm diversity).
   Why SAT/CP (rolling-stones) can't easily handle this:
   The objective maximizes the nonlinear floating-point average distance from
   each selected item to its NEAREST selected neighbor across 275 candidates.

   Showcases:
   - Built-in (n/subset-swap domain)
   - Stateful rich evaluation maps {:value ... :nearest ...} for fast delta updates
   - :parallel-tempering with automatic temperature calibration."
  (:require [clojure.data.csv :as csv]
            [clojure.java.io :as io]
            [mister-rogers.core :as mr]
            [mister-rogers.neighborhood :as n]
            [mister-rogers.random :as rng]))

(defmacro ^:private aget2 [a i j]
  `(aget ^"[D" (aget ~(with-meta a {:tag "[[D"}) ~i) ~j))

(defmacro ^:private aset2 [a i j v]
  `(aset ^"[D" (aget ~(with-meta a {:tag "[[D"}) ~i) ~j (double ~v)))

(defn read-csv-data [filename]
  (with-open [reader (io/reader filename)]
    (let [lines (doall (csv/read-csv reader))
          names (vec (first lines))
          n (count names)
          m (make-array Double/TYPE n n)]
      (doseq [[i row] (map-indexed vector (rest lines))
              [j s] (map-indexed vector row)]
        (aset2 m i j (Double/parseDouble s)))
      {:names names
       :n n
       :ids (vec (range n))
       :dist m})))

(defn- closest-in-group [^"[[D" dist ^long item group]
  (loop [xs (seq group)
         best-other -1
         best-d Double/POSITIVE_INFINITY]
    (if (nil? xs)
      (when (>= best-other 0)
        {:closest best-other :dist best-d})
      (let [other (long (first xs))]
        (if (== other item)
          (recur (next xs) best-other best-d)
          (let [d (aget2 dist item other)]
            (if (< d best-d)
              (recur (next xs) other d)
              (recur (next xs) best-other best-d))))))))

(defn nearest-entry-score
  "Evaluates average distance from each selected item to its nearest neighbor,
   returning a rich evaluation map {:value avg, :nearest {id {:closest c :dist d}}, :sum sum}."
  [{:keys [dist]}]
  (let [^"[[D" d dist]
    (fn [subset]
      (if (< (count subset) 2)
        {:value 0.0 :nearest {} :sum 0.0}
        (let [nearest (reduce (fn [acc item]
                                (assoc acc item (closest-in-group d item subset)))
                              {}
                              subset)
              sum (reduce (fn [^double acc {:keys [dist]}] (+ acc (double dist)))
                          0.0
                          (vals nearest))]
          {:value (/ sum (double (count nearest)))
           :nearest nearest
           :sum sum})))))

(defn nearest-entry-score-delta
  "Incremental update of the nearest-neighbor map on a SubsetSwap move.
   Runs in O(k * (1 + r)) time where r is the number of retained items whose
   previous nearest neighbor was `remove` (typically O(k), worst-case O(k^2))."
  [{:keys [dist]}]
  (let [^"[[D" d dist]
    (fn [{:keys [add remove]} subset {:keys [nearest sum]}]
      (let [new-subset (-> subset (disj remove) (conj add))
            rem-entry (get nearest remove)
            sum-after-rem (- (double sum) (double (or (:dist rem-entry) 0.0)))
            nearest-after-rem (dissoc nearest remove)]
        (if (< (count new-subset) 2)
          {:value 0.0 :nearest {} :sum 0.0}
          (let [;; Update any existing item whose closest was `remove` or who is closer to `add`
                [nearest' sum']
                (reduce
                 (fn [[nmap ^double s] item]
                   (let [item-l (long item)]
                     (if (= item add)
                       (let [{:keys [dist] :as c} (closest-in-group d item-l new-subset)]
                         [(assoc nmap item c) (+ s (double dist))])
                       (let [{old-c :closest old-d :dist} (get nmap item)]
                         (if (= old-c remove)
                           (let [{new-d :dist :as c} (closest-in-group d item-l new-subset)]
                             [(assoc nmap item c) (+ (- s (double old-d)) (double new-d))])
                           (let [d-add (aget2 d item-l (long add))]
                             (if (< d-add (double old-d))
                               [(assoc nmap item {:closest add :dist d-add})
                                (+ (- s (double old-d)) d-add)]
                               [nmap s])))))))
                 [nearest-after-rem sum-after-rem]
                 new-subset)]
            {:value (/ (double sum') (double (count nearest')))
             :nearest nearest'
             :sum sum'}))))))

(defn make-core-subset-problem [data subset-size]
  {:goal        :maximize
   :init        (fn [] (set (rng/sample subset-size (:ids data))))
   :score       (nearest-entry-score data)
   :score-delta (nearest-entry-score-delta data)})

(defn demo
  "Selects a maximally diverse core subset of 20 accessions from examples/data/coresubset.csv."
  ([] (demo 20 2))
  ([subset-size seconds]
   (let [data (read-csv-data "examples/data/coresubset.csv")
         prob (make-core-subset-problem data subset-size)
         res (mr/optimize prob
                          {:strategy     :parallel-tempering
                           :neighborhood (n/subset-swap (:ids data))
                           :replicas     8
                           :stop         {:max-runtime seconds}})]
     (assoc res :selected-names (mapv (:names data) (sort (:solution res)))))))
