(ns advent.2026.test-day3
  (:require [advent.2026.day3 :as d]
            [advent.helpers :as h]
            [clojure.test :refer [deftest is testing]]))

(def ^:private puzzle-input (h/slurp-input 2026 3 h/slurp-lines))

(def ^:private solutions (h/slurp-solutions 2026 3))

(def example1
  ["#...#"
   "....."
   "....."
   "....."
   "#...#"])

(def example1-1
  ["#####"
   "#####"
   "#####"
   "#####"
   "#####"])

(def example1-2
  ["#..#"
   ".##."
   ".##."
   "#..#"])

(deftest puzzle1
  (testing "Examples"
    (is (= 1 (d/puzzle1 example1)))
    (is (= 30 (d/puzzle1 example1-1)))
    (is (= 2 (d/puzzle1 example1-2))))

  (testing "Puzzle input"
    (is (= (first solutions) (d/puzzle1 puzzle-input)))))

(def example2
  ["#..#..#"
   "......."
   "......."
   "#..#..#"
   "......."
   "......."
   "#..#..#"])

(def example2-1
  ["#######"
   "#######"
   "#######"
   "#######"
   "#######"
   "#######"
   "#######"])

(deftest puzzle2
  (testing "Examples"
    (is (= 6 (d/puzzle2 example2)))
    (is (= 196 (d/puzzle2 example2-1))))

  (testing "Puzzle input"
    (is (= (last solutions) (d/puzzle2 puzzle-input)))))
