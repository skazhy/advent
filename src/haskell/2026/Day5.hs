{-|
Module      : Day5
Description : Day 5: Rhythmic Factory

<https://adventofcode.com/2026/day/5>
-}

module Day5 where

import Advent
import Data.Set ((\\), empty, fromList, union, toList, fromList)
import Numeric (showOct)

data Button = Set Int | Mul Int | Div Int | Replace  Char Char | Oct | Bksp

pressButton :: Int -> Button -> Int
pressButton 0 (Set a) = a
pressButton a (Set b) | a < 1000 = read $ show a ++ show b
                      | otherwise = a
pressButton a (Mul b) | a * b < 10000 = a * b
                      | otherwise = a
pressButton a (Div b) = a `div` b
pressButton a (Replace f t) = read $ map replace $ show a where
  replace r | r == f  = t
            | otherwise = r
pressButton a Bksp = floor (fromIntegral a / 10) :: Int
pressButton a Oct | a < 4096 = read $ showOct a ""
                  | otherwise = a

part1 :: [Button] -> Int
part1 buttons =
  sum $ fromList $ [foldl pressButton 0 [a, b, c] | a <- buttons, b <- buttons, c <- buttons]

part2 :: [Button] -> Int
part2 buttons = go empty [0] where
  go seen (x:xs) =
    let vals = fromList $ map (pressButton x) buttons
    in
      go (seen `union` vals) $ xs ++ toList (vals \\ seen)
  go seen _ = sum seen

-- Writing a parser might take longer than actual logic of the puzzle today.
input =
  [ Set 2
  , Mul 6
  , Replace '0' '9'
  , Div 2
  , Set 5
  , Replace '1' '9'
  , Oct
  , Bksp
  , Mul 7
  ]

main = do
    print $ part1 input
    print $ part2 input
