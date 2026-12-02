(ns advent.2026.day2
  "Advent of Code 2026, day 2: Fulminating Farmland"
  (:require [advent.helpers :as h]))

(def puzzle-input (h/slurp-resource "2026/day2.txt" h/slurp-line))

;;; Part 1

(def distances 
  ;;r o y g b v
  [[6 1 2 3 4 5] ; r
   [5 6 1 2 3 4] ; o
   [4 5 6 1 2 3] ; y
   [3 4 5 6 1 2] ; g
   [2 3 4 5 6 1] ; b
   [1 2 3 4 5 6]]) ; v
                   ;
(def col-idx {\r 0 \o 1 \y 2 \g 3 \b 4 \v 5})

(def example-input "obbvb")

(defn puzzle1 [input]
  (last 
   (reduce (fn [[from count] to]
             [to (+ count (get-in distances [(get col-idx from) (get col-idx to)]))])
           [\r 0]
           input)))

;;; Part 2

(def example-2 "rybryb")

(defn color-counts [input]
  (loop [counts (reduce (fn [acc i] (update acc i (fnil inc 0))) {} input)
         dist-order [\r \v \b \g \y \o]
         sorted []]
    (if (seq counts)
      (recur
       (dissoc counts (first dist-order))
       (rest dist-order)
       (conj sorted (get counts (first dist-order) 0)))
      sorted)))

(defn puzzle2 [input]
  (let [inputs (color-counts input)]
    (reduce
     (fn [acc n]
       (dec (+ acc (* 6 n))))
     (* 6 (first inputs))
     (rest inputs))))
