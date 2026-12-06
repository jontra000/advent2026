module P5 (run1, run2, inputLocation) where

import qualified Data.Set as S
import Data.List.Split (splitOn)
import Data.List (intercalate)
import Numeric (showOct)

data Button = Append Int | Multiply Int | Divide Int | Replace String String | Oct | Backspace

run1 :: String -> Int
run1 = solve1 . parse

run2 :: String -> Int
run2 = solve2 . parse

inputLocation :: String
inputLocation = "inputs/input5"

parse :: String -> [Button]
parse = map parseButton . splitOn "] [" . tail . init

parseButton :: String -> Button
parseButton ('*':xs) = Multiply (read xs)
parseButton ('/':xs) = Divide (read xs)
parseButton "oct" = Oct
parseButton "bksp" = Backspace
parseButton xs =
    case splitOn "->" xs of
        [n] -> Append (read n)
        [start, end] -> Replace start end
        _ -> error $ "Invalid button: " ++ xs

solve1 :: [Button] -> Int
solve1 = sum . reachableValues (S.singleton 0) S.empty 3

reachableValues :: S.Set Int -> S.Set Int -> Int -> [Button] -> S.Set Int
reachableValues _ values 0 _ = values
reachableValues currentValues allValues buttonPresses buttons
    | S.null currentValues = allValues
    | otherwise = reachableValues newValues' (S.union newValues' allValues) (buttonPresses - 1) buttons 
        where newValues = S.fromList [pushButton x button | x <- (S.toList currentValues), button <- buttons]
              newValues' = (S.\\) newValues allValues

pushButton :: Int -> Button -> Int
pushButton x op 
    | result > 9999 = x
    | otherwise = result
    where result = pushButton' x op

pushButton' :: Int -> Button -> Int
pushButton' x (Append y) = x * 10 + y
pushButton' x (Multiply y) = x * y
pushButton' x (Divide y) = x `div` y
pushButton' x (Replace a b) = read $ replace a b (show x)
pushButton' x Oct = read $ showOct x ""
pushButton' x Backspace = x `div` 10

replace :: Eq a => [a] -> [a] -> [a] -> [a]
replace old new = intercalate new . splitOn old

solve2 :: [Button] -> Int
solve2 = sum . reachableValues (S.singleton 0) S.empty 10000