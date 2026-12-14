module P10 (run1, run2, inputLocation) where

import qualified Data.Map as M
import qualified Data.Set as S
import Data.List.Split (splitOn)
import Lib (textToCoordMap, Coord, astar, dijkstra, move, Direction (..))
import Data.Maybe (mapMaybe, fromJust)
import Data.List (sortOn)
import Control.Parallel.Strategies (parMap, rseq)

data Item = Robot | Shelter | Empty deriving (Eq, Show)
type Graph = M.Map Coord Item
type LocationSet = S.Set (S.Set Coord)
data State2 = State2 LocationSet LocationSet deriving Show -- previously seen states, current states

run1 :: String -> Int
run1 = solve1 . parse

run2 :: String -> Int
run2 = solve2 . parse

inputLocation :: String
inputLocation = "inputs/input10"

parse :: String -> [Graph]
parse = map parseRegion . splitRegions . lines

splitRegions :: [String] -> [[String]]
splitRegions = splitOn [""]

parseRegion :: [String] -> Graph
parseRegion = M.map parseChar . M.filter (/= '#') . textToCoordMap . unlines

parseChar :: Char -> Item
parseChar 'S' = Shelter
parseChar '.' = Empty
parseChar '@' = Robot
parseChar c = error $ "Bad character in input: " ++ [c]

solve1 :: [Graph] -> Int
solve1 = product . map solveRegion

solveRegion :: Graph -> Int
solveRegion region = sum $ map (solveRobot region) $ M.keys $ M.filter (==Robot) region

solveRobot :: Graph -> Coord -> Int
solveRobot region start = minimum $ mapMaybe (\shelter -> dijkstra neighboursF ((==) shelter) start) shelters
    where shelters = M.keys $ M.filter (==Shelter) region
          neighboursF = map (\c -> (c,1)) . filter (`M.member` region) . neighbours

neighbours :: Coord -> [Coord]
neighbours (x,y) = [(x+1,y), (x-1,y), (x,y+1), (x,y-1)]

solve2 :: [Graph] -> Int
solve2 = product . parMap rseq solveRegionBroadcast

solveRegionBroadcast :: Graph -> Int
solveRegionBroadcast region = fromJust $ astar (broadcast (M.keysSet region)) h ((==) targetLocs) startLocs
    where startLocs = sortOn (fst) $ S.toList $ M.keysSet (M.filter (==Robot) region)
          targetLocs = sortOn (fst) $ S.toList $ M.keysSet (M.filter (==Shelter) region)
          targetDistances = floodFill 0 (M.keysSet region) (M.keysSet (M.filter (==Shelter) region))
          h = (maximum . map ((M.!) targetDistances))

broadcast ::  S.Set Coord -> [Coord] -> [([Coord], Int)]
broadcast region loc = map (broadcastStep region loc) [DirLeft, DirRight, DirDown, DirUp]

broadcastStep :: S.Set Coord -> [Coord] -> Direction -> ([Coord], Int)
broadcastStep region loc dir = (map (stepCoord region dir) loc, 1)

stepCoord :: S.Set Coord -> Direction -> Coord -> Coord
stepCoord region dir c =
    let c' = move dir c
    in  if S.member c' region then c' else c

floodFill :: Int -> S.Set Coord -> S.Set Coord -> M.Map Coord Int
floodFill steps unfilled currentSets
    | null unfilled = M.empty
    | otherwise =
        let currentSets' = S.unions $ S.map (S.fromList . neighbours) currentSets
            unfilled' = (S.\\) unfilled currentSets
        in  M.union (M.fromSet (const steps) currentSets) (floodFill (steps+1) unfilled' currentSets')