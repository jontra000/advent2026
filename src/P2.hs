module P2 (run1, run2, inputLocation) where

import Data.List (partition, sort)

run1 :: String -> Int
run1 = solve1 . parse

run2 :: String -> Int
run2 = solve2 . parse

inputLocation :: String
inputLocation = "inputs/input2"

parse :: String -> [Int]
parse = map parseWaypoint

parseWaypoint :: Num a => Char -> a
parseWaypoint 'r' = 0
parseWaypoint 'o' = 1
parseWaypoint 'y' = 2
parseWaypoint 'g' = 3
parseWaypoint 'b' = 4
parseWaypoint 'v' = 5
parseWaypoint c = error $ "Invalid waypoint code: " ++ [c]

solve1 :: [Int] -> Int
solve1 program = sum $ zipWith distance (0 : program) program

distance :: Int -> Int -> Int
distance a b
    | b > a = b - a
    | otherwise = 6 + b - a

solve2 :: [Int] -> Int
solve2 = solve1 . optimiseProgram

optimiseProgram :: [Int] -> [Int]
optimiseProgram program =
    let (zeros, others) = partition (==0) program
    in  zeros ++ reverse (sort others)