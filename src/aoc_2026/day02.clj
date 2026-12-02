(ns aoc-2026.day02
  (:require [aoc.utils :as u]
            [clojure.core.reducers :as r]))

(def offset {"r" 0 "o" 1 "y" 2 "g" 3 "b" 4 "v" 5})

(defn distance [a b] (if (= a b) 6 (mod (- (offset b) (offset a)) 6))) 

(defn step 
  [state x]
  {:pos x :distance (+ (get state :distance) (distance (get state :pos) x))})
  
  
(defn part1 [lines] 
  (r/reduce 
    step
    {:pos "r" :distance 0}
    (map str (first lines))))
 
(defn p2-val [x] (distance "r" x))
(defn p2-compare [a b] (> (p2-val a) (p2-val b)))

(defn part2 [lines] 
  (->> (map str (first lines))
      (sort p2-compare)
      (apply str)
      (vector)
      (part1)))
 

(defn -main [& _]
  (let [in (u/lines 2)]
    (println "test: " (part2 ["roygbvroygbvroygbv"])) 
    (println "Part 1:" (part1 in))
    (println "Part 2:" (part2 in))))

