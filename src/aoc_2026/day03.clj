(ns aoc-2026.day03
  (:require [aoc.utils :as u]
            [clojure.core.reducers :as r]
            [clojure.math.combinatorics :as combo]))

(def value {\. 0 \# 1})

(defn into-matrix [lines] (mapv #(mapv value %) lines))

(defn dot [u v]
  (reduce + (map * u v)))

(defn transpose [m]
  (apply mapv vector m))

(defn mat-mul [a b]
  (let [bt (transpose b)]
    (mapv (fn [row]
            (mapv #(dot row %) bt))
          a)))

(defn upper-triangle [m]
  (let [n (count m)]
    (for [r (range n)
          c (range (inc r) n)]
      (get-in m [r c]))))

(defn gram [m]
  (mapv (fn [r] (mapv #(dot r %) m)) m))


(defn indices-in-row [matrix n] 
  (->> 
    (zipmap (range) (matrix n)) 
    (filter #(= 1 (val %)))
    (map #(vector n (key %)))))

(defn check-square [[x a] [y b] m]
  "assume a = x"  
  (let [d  (abs (- y x))
        d' (abs (- b a))
        [dx dy] (mapv - [x a] [y b])
        [x' a'] [(- x dy) (+ a dx)]
        [y' b'] [(- y dy) (+ b dx)]]
     (and (= 1 (get-in m [x' a']) (get-in m [y' b'])))))

(defn part1 [lines] 
  (let [m (into-matrix lines)
        c (count m)]
    (->> 
      (range c) 
      (mapcat #(combo/combinations (indices-in-row m %) 2))
      (filter #(check-square (first %) (second %) m))
      (count)))) 

(defn squares-on-edge [p q m]
  (let [[dr dc] (mapv - q p)
        rot [(- dc) dr]
        on? #(= 1 (get-in m %))]
    (count (filter 
             #(and 
                (on? (mapv + p %)) 
                (on? (mapv + q %)))
             [rot (mapv - rot)]))))
   
(defn part2 [lines] 
  (let [points (vec (for [[r row] (map-indexed vector lines)
                          [c ch] (map-indexed vector row)
                          :when (= ch \#)]
                      [r c]))
        on? (set points)]
    (count (for [[r1 c1] points
                 [r2 c2] points 
                 :let [dr (- r2 r1) dc (- c2 c1)]
                 :when (and 
                         (>= dr 0) (pos? dc)
                         (on? [(- r2 dc) (+ c2 dr)])
                         (on? [(- r1 dc) (+ c1 dr)]))]
              1))))
                          
                
(defn part2-old [lines] 
  (let [m (into-matrix lines)
        c (count m)]
    (->> 
      (range c) 
      (mapcat #(indices-in-row m %))
      (#(combo/combinations % 2))
      (map #(squares-on-edge (first %) (second %) m))
      (reduce +)
      (#(quot % 4))))) 

(defn rectangles[lines] ( ->> (into-matrix lines) (gram) (upper-triangle) (filter #(>= % 2)) (map #(quot (* % (dec %)) 2)) (reduce +)))

(defn -main [& _]
  (let [in (u/lines 3)]
    ; (println "most occurring: " (most-occuring in 5))
    (println "Part 1:" (part1 in))
    (println "Part 2:" (part2 in))))

