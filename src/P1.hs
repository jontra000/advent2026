module P1 (run1, run2, inputLocation) where

import Data.List (sortOn, group, sort)

run1 :: String -> Int
run1 = solve1 . parse

run2 :: String -> Int
run2 = solve2 . parse

inputLocation :: String
inputLocation = "inputs/input1"

parse :: String -> [Int]
parse = map read . lines

solve1 :: [Int] -> Int
solve1 = product . take 3 . map head . reverse . sortOn length . group . sort

solve2 :: [Int] -> Int
solve2 = product . take 3 . map head . sortOn length . group . sort