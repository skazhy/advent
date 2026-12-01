{-|
Module      : Day1
Description : Day 1: Dusty Shed

<https://adventofcode.com/2026/day/1>
-}

module Day1 where

import Advent
import Data.List (sortBy)
import Data.Map (alter, empty, toList)
import Data.Tuple (fst)

inc :: Maybe Int -> Maybe Int
inc Nothing = Just 1
inc (Just i) = Just $ i + 1

valSorter :: (k, Int) -> (k, Int) -> Ordering
valSorter (_, a) (_, b) = compare b a

frequencies :: [Int] -> [(Int, Int)]
frequencies = sortBy valSorter . toList . foldl (\m x -> alter inc x m) empty

main = do
    input <- parsedInput (2026, 1) (frequencies . intLines)
    print $ product $ map fst $ take 3 input
    print $ product $ map fst $ take 3 $ reverse input
