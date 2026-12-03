module P3 (run1, run2, inputLocation) where

import qualified Data.Map as M
import qualified Data.Set as S
import Lib (textToCoordMap, Coord, subtractCoords)

type Trees = S.Set Coord

run1 :: String -> Int
run1 = solve1 . parse

run2 :: String -> Int
run2 = solve2 . parse

inputLocation :: String
inputLocation = "inputs/input3"

parse :: String -> S.Set Lib.Coord
parse = M.keysSet . M.filter (=='#') . textToCoordMap

solve1 :: Trees -> Int
solve1 trees = sum $ map (countAlignedSquares trees) $ S.toList trees

solve2 :: Trees -> Int
solve2 trees = sum $ map (countRotatedSquares trees) $ S.toList trees

countAlignedSquares :: Trees -> Coord -> Int
countAlignedSquares = countSquares (==)

countRotatedSquares :: Trees -> Coord -> Int
countRotatedSquares = countSquares (>=)

countSquares :: (Int -> Int -> Bool) -> Trees -> Coord -> Int
countSquares yCondition trees c@(x,y) =
    let pairs = S.toList $ S.filter ((> x) . fst) $ S.filter (yCondition y . snd) trees
        vectors = map (`Lib.subtractCoords` c) pairs  
        squareCorners = map (cornersFromVector c) vectors
    in  length $ filter (all (`S.member` trees)) squareCorners

cornersFromVector :: Coord -> Coord -> [Coord]
cornersFromVector (x,y) (dx, dy) = [(x-dy, y+dx), (x-dy+dx, y+dx+dy)]
