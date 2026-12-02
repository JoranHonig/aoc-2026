(ns aoc-2026.day01
  (:require [aoc.utils :as u]
            [clojure.core.reducers :as r]))



(defn count-occurences
  "counts the number of occurrences of each distinct item in a sequence"
  [numbers]
  (r/fold 
    (r/monoid #(merge-with + %1 %2) (constantly {}))
    (fn [agg x] (update agg x (fnil inc 0)))
    numbers))

(defn ordered-occuring 
  [numbers n order]
  (->> 
    numbers 
    (count-occurences)
    (sort-by val order)
    (take n)))

(defn part1 [lines]
  (r/fold * (map #(Integer/parseInt (first %1)) (ordered-occuring lines 3 >))))

(defn part2 [lines] 
  (r/fold * (map #(Integer/parseInt (first %1)) (ordered-occuring lines 3 <))))

(defn -main [& _]
  (let [in (u/lines 1)]
    ; (println "most occurring: " (most-occuring in 5))
    (println "Part 1:" (part1 in))
    (println "Part 2:" (part2 in))))
