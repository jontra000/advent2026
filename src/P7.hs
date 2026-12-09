module P7 (run1, run2, inputLocation) where

import qualified Data.Map as M
import Lib (toPair)
import Data.List.Split (splitOn)
import Data.List (nub)
import Data.Maybe (mapMaybe)

type RatCoord = (Rational, Rational)
data MatrixRow = MatrixRow (M.Map String Rational) RatCoord deriving Show
type Matrix = [MatrixRow]
data Instruction = Absolute String RatCoord | Relative String String RatCoord | Average String String String deriving (Eq, Show)

run1 :: String -> RatCoord
run1 = solve1 . parse

run2 :: String -> RatCoord
run2 = solve2 . parse

inputLocation :: String
inputLocation = "inputs/input7"

parse :: String -> [Instruction]
parse = map parseLine . lines

parseLine :: String -> Instruction
parseLine = parseInstruction . words

parseInstruction :: [String] -> Instruction
parseInstruction (node:"is":"at":coord:_) = Absolute node (parseCoord coord)
parseInstruction (node:"is":coord:"from":object:_) = Relative node object (parseCoord coord)
parseInstruction (node:"is":"between":nodeA:"and":nodeB:_) = Average node nodeA nodeB
parseInstruction e = error $ "Bad instruction: " ++ unwords e

parseCoord :: String -> RatCoord
parseCoord = toPair . map readCoord . splitOn ","

readCoord :: String -> Rational
readCoord ('+':s) = toRational $ read s
readCoord s = toRational $ read s

solve1 :: [Instruction] -> RatCoord
solve1 = solve "SHOVEL"

solve2 :: [Instruction] -> RatCoord
solve2 = solve "X"

solve :: String -> [Instruction] -> RatCoord
solve target = lookupResult target . labelSolutions . gaussJordan . makeMatrix

lookupResult :: String -> M.Map String RatCoord -> RatCoord
lookupResult s m = m M.! s

makeMatrix :: [Instruction] -> Matrix
makeMatrix = map makeMatrixRow

makeMatrixRow :: Instruction -> MatrixRow
makeMatrixRow (Absolute s c) = MatrixRow (M.singleton s 1) c
makeMatrixRow (Relative a b c) = MatrixRow (M.fromList [(a, 1), (b, -1)]) c
makeMatrixRow (Average a b c) = MatrixRow (M.fromList [(a, 2), (b, -1), (c, -1)]) (0,0)

gaussJordan :: Matrix -> Matrix
gaussJordan m = fst $ foldl step ([], m) names
    where
        names = nub $ concatMap (\(MatrixRow row _) -> M.keys row) m
        
        pickPivot :: String -> Matrix -> Maybe (MatrixRow, Matrix)
        pickPivot c rs = case break ((/=0) . columnValue c) rs of
            (_, []) -> Nothing
            (before, p:after) -> Just (p, before ++ after)

        step :: (Matrix, Matrix) -> String -> (Matrix, Matrix)
        step rows@(done, rest) c = 
            case pickPivot c rest of
                Nothing -> rows
                Just (MatrixRow p (rx, ry), others) ->
                    let norm = p M.! c
                        p' = M.map (/ norm) p
                        r' = (rx / norm, ry / norm)
                        newPivot = MatrixRow p' r'
                    in (map (elimRows c newPivot) done ++ [newPivot], map (elimRows c newPivot) others)

elimRows :: String -> MatrixRow -> MatrixRow -> MatrixRow
elimRows colName (MatrixRow mPivot cPivot) row@(MatrixRow m c) 
    | pivotValue == 0 = row
    | otherwise = MatrixRow (elimMap pivotValue mPivot m) (elimCoord pivotValue cPivot c)
    where pivotValue = -(columnValue colName row)

elimCoord :: Rational -> RatCoord -> RatCoord -> RatCoord
elimCoord c (xPivot, yPivot) (x,y) = (x + xPivot * c, y + yPivot * c)

elimMap :: Rational -> M.Map String Rational -> M.Map String Rational -> M.Map String Rational
elimMap x mPivot m = M.filter (/= 0) $ M.unionWith (+) m $ M.map ((*)x) mPivot 

columnValue :: String -> MatrixRow -> Rational
columnValue c (MatrixRow r _) = M.findWithDefault 0 c r 

labelSolutions :: Matrix -> M.Map String RatCoord
labelSolutions = M.fromList . mapMaybe labelSolution

labelSolution :: MatrixRow -> Maybe (String, RatCoord)
labelSolution (MatrixRow row (resultX, resultY)) =
    case M.toList $ M.filter ((/=) 0) row of
        [(s, c)] -> Just (s, (resultX / c, resultY / c))
        _ -> Nothing 