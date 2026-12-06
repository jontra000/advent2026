module P4 (run1, run2, inputLocation) where

import Data.Maybe (fromJust)
import Data.List.Split (chunksOf)
import Data.List (find, transpose, nub)

data Colour = Free | Red | Orange | Yellow | Green | Blue | Violet deriving Eq

run1 :: String -> Int
run1 = solve1 . parse

run2 :: String -> Int
run2 = solve2 . parse

inputLocation :: String
inputLocation = "inputs/input4"

parse :: String -> [[Colour]]
parse = map parseLine . lines

parseLine :: String -> [Colour]
parseLine = map parseColour

parseColour :: Char -> Colour
parseColour '?' = Free
parseColour 'r' = Red
parseColour 'o' = Orange
parseColour 'y' = Yellow
parseColour 'g' = Green
parseColour 'b' = Blue
parseColour 'v' = Violet
parseColour c = error $ "Bad colour code: " ++ [c]

solve1 :: [[Colour]] -> Int
solve1 = sum . map minimumInstructionSequence

minimumInstructionSequence :: [Colour] -> Int
minimumInstructionSequence s = fromJust $ find (instructionsFit s) [1..]

instructionsFit :: [Colour] -> Int -> Bool
instructionsFit s i = all allMatch $ transpose (chunksOf i s)

allMatch :: [Colour] -> Bool
allMatch = (< 2) . length . nub . filter (/= Free)

solve2 :: [[Colour]] -> Int
solve2 = minimumInstructionSequence . concat