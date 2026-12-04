(ns aoc-2026.day04
  (:require [aoc.utils :as u]))

(defn pad [a l] 
  (concat a (repeat (- l (count a)) \?)))

(defn c-merge [a b]
  (cond
    (= a \?) b
    (= b \?) a 
    (= a b)  a))

(defn b-merge 
  ([] "")
  ([a b]
   (when (and a b)
     (let [n (max (count a) (count b))
           m (map c-merge (pad a n) (pad b n))]
       (when (every? some? m) (apply str m))))))    

(defn valid-length-instructionset?
  [barcode length]
  (->> 
    (partition-all length barcode)
    (reductions b-merge)
    (every? some?)))
      

(defn optimal-instruction-size 
  [barcode]
  (->>
    (iterate inc 1)
    (filter #(valid-length-instructionset? barcode %)) 
    (first)))

(defn part1 [lines] (transduce (map optimal-instruction-size) + lines))
(defn part2 [lines] (->> lines (apply str) (optimal-instruction-size))) 

(defn -main [& _]
  (let [in (u/lines 4)]
    (println "Part 1:" (part1 in))
    (println "Part 2:" (part2 in))))
