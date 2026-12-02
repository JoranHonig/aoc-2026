(ns aoc-2026.day02
  (:require [aoc.utils :as u]
            [clojure.core.reducers :as r]))

(def offset (zipmap "roygbv" (range)))

(defn distance [a b] (if (= a b) 6 (mod (- (offset b) (offset a)) 6))) 

(defn step 
  [state x]
  {:pos x :distance (+ (get state :distance) (distance (get state :pos) x))})
  
  
(defn part1 [lines] 
  (r/reduce 
    step
    {:pos \r :distance 0}
    (first lines)))
 
(defn part2 [lines] 
  (->> (first lines)
      (sort-by #(distance \r %) >)
      (apply str)
      (vector)
      (part1)))

(defn part2-alt [lines] (- (* 6 (count (first lines))) 5))

(defn -main [& _]
  (let [in (u/lines 2)]
    (println "Part 1:" (part1 in))
    (println "Part 2:" (part2-alt in))))

