(ns advent.2026.test-day2
  (:require [advent.2026.day2 :as d]
            [advent.helpers :as h]
            [clojure.test :refer [deftest is testing]]))

(def ^:private puzzle-input (h/slurp-input 2026 2 h/slurp-line))

(def ^:private solutions (h/slurp-solutions 2026 2))

(deftest puzzle1
  (testing "Examples"
    (is (= 16 (d/puzzle1 "obbvb")))
    (is (= 30 (d/puzzle1 "vbgyor")))
    (is (= 35 (d/puzzle1 "vvvvvv"))))

  (testing "Puzzle input"
    (is (= (first solutions) (d/puzzle1 puzzle-input)))))

(deftest puzzle2
  (testing "Examples"
    (is (= 32 (d/puzzle2 "rybryb")))
    (is (= 33 (d/puzzle2 "vrvbvg")))
    (is (= 55 (d/puzzle2 "groovyyoyo")))
    (is (= 103 (d/puzzle2 "roygbvroygbvroygbv"))))

  (testing "Puzzle input"
    (is (= (last solutions) (d/puzzle2 puzzle-input)))))
