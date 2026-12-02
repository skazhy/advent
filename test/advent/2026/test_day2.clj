(ns advent.2026.test-day2
  (:require [advent.2026.day2 :as d]
            [clojure.test :refer [deftest is testing]]))

(deftest puzzle1
  (testing "Examples"
    (is (= 16 (d/puzzle1 "obbvb")))
    (is (= 30 (d/puzzle1 "vbgyor")))
    (is (= 35 (d/puzzle1 "vvvvvv"))))

  (testing "Puzzle input"
    (is (= 3228 (d/puzzle1 d/puzzle-input)))))

(deftest puzzle2
  (testing "Examples"
    (is (= 32 (d/puzzle2 "rybryb")))
    (is (= 33 (d/puzzle2 "vrvbvg")))
    (is (= 55 (d/puzzle2 "groovyyoyo")))
    (is (= 103 (d/puzzle2 "roygbvroygbvroygbv"))))

  (testing "Puzzle input"
    (is (= 5443 (d/puzzle2 d/puzzle-input)))))
