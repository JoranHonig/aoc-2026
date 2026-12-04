(ns aoc-2026.day04
  (:require [aoc.utils :as u]
            [clojure.core.reducers :as r]))

(defn c-eq? [a b] (or (= a b) (= \? a) (= \? b)))
(defn b-eq? [a b] (every? true? (map c-eq? a b)))
(defn pick  [a b] (if (= a \?) b a))

(defn pad [a l] 
  (concat a (repeat (- l (count a))\?)))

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
  (loop [length 1]
    (if (valid-length-instructionset? barcode length)
      length
      (recur (inc length)))))



(defn part1 [lines] (->> lines (map optimal-instruction-size) (reduce +)))
(defn part2 [lines] (->> lines (apply str) (optimal-instruction-size))) 

(defn -main [& _]
  (let [in (u/lines 4)]
    ; (println "most occurring: " (most-occuring in 5))
    (println "Part 1:" (part1 in))
    (println "Part 2:" (part2 in))))
