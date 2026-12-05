(ns aoc-2026.day05
  (:require [aoc.utils :as u]
            [clojure.core.match :refer [match]]
            [clojure.string :as str]
            [clojure.set :as set]
            [clojure.math.combinatorics :as combo]))


(defn drop-last-char [s]
  (subs s 0 (dec (count s))))


(defn parse-instruction
  [instruction]
  (condp re-matches instruction
    #"(\d+)->(\d+)" :>> (fn [[_ a b]] [:into (first a) (first b)])
    #"(\d+)"        :>> (fn [[_ a]]   [:num (parse-long a)])
    #"\*(\d+)"      :>> (fn [[_ a]]   [:mul (parse-long a)])
    #"/(\d+)"       :>> (fn [[_ a]]   [:div (parse-long a)])
    #"oct"          [:oct]        
    #"bksp"         [:bksp]))

(defn evaluate-instruction 
  [state instruction]
  (match instruction
        [:into a b] (parse-long (str/replace (str state) a b))
        [:num n]    (parse-long (str state n))
        [:mul n]    (* state n)
        [:div n]    (quot state n)
        [:oct]      (parse-long (Long/toOctalString state))
        [:bksp]     (quot state 10)
        :else       state)) 

(defn truncated-evaluate-instruction
  [state instruction]
  (let [res (evaluate-instruction state instruction)]
    (if (> res 9999) state res)))
     

(defn instructions-from-line [line] (->> (re-seq #"\[([^\]]+)\]" line) (map second) (map parse-instruction)))

(defn options-from-state [state instructions] (set (map #(truncated-evaluate-instruction state %) instructions)))

(defn expand [instructions [s w]]
  (let [x     (first w)
        new   (set/difference (options-from-state x instructions) s)] 
      [(set/union new s) (into (disj w x) new)]))

(defn f-possible-numbers 
  [instructions]
  (->> 
    [#{0} #{0}]
    (iterate (partial expand instructions))
    (drop-while (comp seq second))
    (ffirst)))

(defn possible-numbers 
  [instructions]
  (loop [numbers #{0}
         new     [0]]
    (if (empty? new) 
      numbers
      (let [cursor   (first new)
            options  (set/difference (options-from-state cursor instructions) numbers)
            new'     (into (rest new) options)
            numbers' (set/union options numbers)]
        (if (empty? new) numbers' (recur numbers' new'))))))
          
      
         
(defn part1 [lines] 
  (->>
    (instructions-from-line (first lines))
    (#(mapcat (partial combo/selections %) (range 4)))
    (map #(reduce evaluate-instruction 0 %))
    (distinct)
    (reduce +)))

(defn part2 [lines] 
  (->>
    (instructions-from-line (first lines))
    (f-possible-numbers)
    (reduce +)))
    

(defn -main [& _]
  (let [in (u/lines 5)]
    (println "Part 1:" (part1 in))
    (println "Part 2:" (part2 in))))
