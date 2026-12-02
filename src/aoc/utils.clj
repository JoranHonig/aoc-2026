(ns aoc.utils
  (:require [clojure.java.io :as io]
            [clojure.string :as str]))

(defn input [day]
  (slurp (io/resource (format "day%02d.txt" day))))

(defn lines [day]
  (str/split-lines (input day)))
