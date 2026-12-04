{-|
Module      : Day4
Description : Day 4: Perilous Pier

<https://adventofcode.com/2026/day/4>
-}

module Day4 where

import Advent
import Data.Bifunctor (first)
import Data.List (inits)

resolveWildcard :: Char -> Char -> Char
resolveWildcard '?' b = b
resolveWildcard a _ = a

mergeSegments :: String -> String -> String
mergeSegments a b = zipWith resolveWildcard a b ++ drop (length b) a

--- Go through the barcode to uncover all ? wildcard colors
--- by going cycling through the full barcode and replacing ?s in the instruction
--- with a known color in particular position
resolveWildcards :: String -> String -> String
resolveWildcards ins [] = ins
resolveWildcards ins barcode = uncurry resolveWildcards $ first (mergeSegments ins) $ splitAt (length ins) barcode

validInstruction :: String -> String -> Bool
validInstruction ins barcode =
  all (\(a,b) -> b == '?' || a == b) $ zip (cycle $ resolveWildcards ins barcode) barcode

instructionLength :: String -> Int
instructionLength b =
  go $ tail $ inits b
  where
    go (x:xs) | validInstruction x b = length x
              | otherwise = go xs
    go [] = length b

main = do
    input <- parsedInput (2026, 4) lines
    print $ sum $ map instructionLength input
    print $ instructionLength $ concat input
