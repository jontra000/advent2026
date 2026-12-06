module P6 (run1, run2, inputLocation) where

import qualified Data.Map as M
import Lib (toPair, Coord, addCoords, subtractCoords)
import Data.List.Split (splitOn)
import Data.List (transpose)
import Data.Tuple (swap)

type Grid = M.Map String [String]
type OrientedGrid = M.Map String Coord

run1 :: String -> String
run1 = solve1 . parse

run2 :: String -> Coord
run2 = solve2 . parse

inputLocation :: String
inputLocation = "inputs/input6"

parse :: String -> Grid
parse = makeGrid . concatMap parseLine . lines

parseLine :: String -> [(String, [String])]
parseLine = makeConnections . toPair . map (splitOn ",") . splitOn "-"

makeConnections :: ([a], [a]) -> [(a, [a])]
makeConnections (as, bs) = concat [[(a,[b]), (b,[a])] | a <- as, b <- bs]

makeGrid :: [(String, [String])] -> Grid
makeGrid = M.fromListWith (++)

solve1 :: Grid -> String
solve1 xs
    | null xs = error "Couldn't find centre"
    | length xs == 1 = head $ M.keys xs
    | otherwise = 
        let (edges, inner) = M.partition ((<4) . length) xs
            xs' = removeConnections (M.keys edges) inner
        in  solve1 xs'

solve2 :: Grid -> Coord
solve2 = (M.! "2026") . orientGrid . labelGrid

labelGrid :: Grid -> OrientedGrid
labelGrid grid = labelCoords grid corner
    where corner = head $ M.keys $ M.filter ((==2) . length) grid

orientGrid :: OrientedGrid -> OrientedGrid
orientGrid = head . filter fitsGrid . map shiftId1 . transformGrid

transformGrid :: OrientedGrid -> [OrientedGrid]
transformGrid grid =
    let rotations = take 4 (iterate rotateGrid grid)
    in  rotations ++ map flipGrid rotations

fitsGrid :: OrientedGrid -> Bool
fitsGrid grid = (grid M.! "2" == (29,59)) && (grid M.! "3" == (56,35))

rotateGrid :: OrientedGrid -> OrientedGrid
rotateGrid = M.map (\(x,y) -> (-y,x))

flipGrid :: OrientedGrid -> OrientedGrid
flipGrid = M.map swap

shiftId1 :: OrientedGrid -> OrientedGrid
shiftId1 grid =
    let id1 = grid M.! "1"
        offset = subtractCoords (47,30) id1
    in  M.map (addCoords offset) grid

removeConnections :: [String] -> Grid -> Grid 
removeConnections edges = M.map (removeConnections' edges)

removeConnections' :: [String] -> [String] -> [String]
removeConnections' toRemove = filter (`notElem` toRemove)

labelCoords :: Grid -> String -> OrientedGrid
labelCoords grid corner = makeRows grid [topRow]
    where edges = M.filter ((<4) . length) grid
          nextNode = head (grid M.! corner)
          topRow = makeRow [corner] nextNode (M.delete corner edges)

makeRows :: Grid -> [[String]] -> OrientedGrid
makeRows grid prevRows@(lastRow:_) = case nextRow of
    [] -> toCoords $ reverse prevRows
    [nextRow'] -> makeRows grid (nextRow' : prevRows)
    x -> error $ "Can't make grid: " ++ show x
    where prevNodes = concat prevRows
          nextRow = transpose $ map (filter (`notElem` prevNodes) . (M.!) grid) lastRow
makeRows _ [] = error "Make rows must be called with first row."

makeRow :: [String] -> String -> Grid -> [String]
makeRow currentEdge currentNode remainingEdges =
    if length connectingNodes == 2
    then reverse $ currentNode : currentEdge
    else makeRow (currentNode : currentEdge) nextNode (M.delete currentNode remainingEdges)
        where connectingNodes = remainingEdges M.! currentNode
              nextNode = head (filter (`M.member` remainingEdges) connectingNodes) 
          
toCoords :: [[String]] -> OrientedGrid
toCoords = M.fromList . concat . zipWith (\y row -> zipWith (\x label -> (label, (x,y))) [0..] row) [0..]