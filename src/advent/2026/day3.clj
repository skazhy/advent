(ns advent.2026.day3
  "Advent of Code 2026, day 3: Foggy Forest"
  (:require [advent.helpers :as h]))

(def puzzle-input (h/slurp-resource "2026/day3.txt" h/slurp-lines))

(defn tree? [grid [ x y]]
  (= \# (get-in grid [y x])))

(defn largest-square [grid x y]
  (min (- (count (get grid y)) x 1)
       (- (count grid) y 1)))

(defn squares-in-grid [squares-fn grid]
  (reduce (fn [acc y]
            (reduce (fn [acc x]
                      (+ acc (squares-fn grid x y)))
                    acc
                    (range (dec (count (get grid y))))))
          0
          (range (dec (count grid)))))


(defn offset-coords [x y len offset]
  [[(+ offset x) y]
   [x (- (+ len y) offset)]
   [(+ len x) (+ offset y)]
   [(- (+ len x) offset) (+ len y)]])

;;; Part 1 - counting squares

(defn square? [grid x y len]
  (->> (offset-coords x y len 0)
       (every? #(tree? grid %))))

(defn squares-in-pos-1 [grid x y]
  (if (tree? grid [x y])
    (loop [len (largest-square grid x y) c 0]
      (if (= 0 len)
        c
        (recur (dec len) (if (square? grid x y len) (inc c) c))))
    0))

(defn puzzle1 [input]
  (squares-in-grid squares-in-pos-1 input))

;;; Part 2 - couting squares in all rotations

(defn rotated-squares [grid x y len]
  (->> (range len)
       (map #(offset-coords x y len %))
       (reduce
        (fn [acc coords]
          (if (every? #(tree? grid %) coords)
            (inc acc)
            acc))
        0)))

(defn squares-in-pos-2 [grid x y]
  (loop [len (largest-square grid x y) c 0]
    (if (= 0 len)
      c
      (recur (dec len) (+ c (rotated-squares grid x y len))))))

(defn puzzle2 [input]
  (squares-in-grid squares-in-pos-2 input))
