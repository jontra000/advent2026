module Lib (toPair, groupByCount, memoize, dijkstra, textToCoordMap, Coord, addCoords, subtractCoords, mulCoord, Direction(..), move, rotateRight, rotateLeft, reverseDir) where

import qualified Data.Map as M

type Coord = (Int, Int)
data Direction = DirUp | DirDown | DirLeft | DirRight deriving (Eq, Ord, Show)

textToCoordMap :: String -> M.Map Coord Char
textToCoordMap input = M.fromList [ ((j, i), v) | (i, line) <- zip [0 ..] (lines input), (j, v) <- zip [0 ..] line ]

addCoords :: Coord -> Coord -> Coord
addCoords (x1, y1) (x2, y2) = (x1+x2, y1+y2)

subtractCoords :: Coord -> Coord -> Coord
subtractCoords (x1,y1) (x2,y2) = (x1-x2, y1-y2)

mulCoord :: Int -> Coord -> Coord
mulCoord n (x,y) = (n*x,n*y)

move :: Direction -> Coord -> Coord
move DirUp (x,y) = (x, y-1)
move DirDown (x,y) = (x,y+1)
move DirLeft (x,y) = (x-1,y)
move DirRight (x,y) = (x+1,y)

rotateRight :: Direction -> Direction
rotateRight DirUp = DirRight
rotateRight DirRight = DirDown
rotateRight DirDown = DirLeft
rotateRight DirLeft = DirUp

rotateLeft :: Direction -> Direction
rotateLeft DirUp = DirLeft
rotateLeft DirRight = DirUp
rotateLeft DirDown = DirRight
rotateLeft DirLeft = DirDown

reverseDir :: Direction -> Direction
reverseDir DirUp = DirDown
reverseDir DirLeft = DirRight
reverseDir DirRight = DirLeft
reverseDir DirDown = DirUp

type DistanceMap a = M.Map a Int
data Node a = Node Int (DistanceMap a)
type UnvisitedNodes a = M.Map a (Maybe Int)
type Nodes a = M.Map a (Node a)

dijkstra :: Ord a => Nodes a -> a -> a -> Maybe Int
dijkstra nodes start = dijkstra' nodes (M.map (const Nothing) nodes) (Just (start, 0))

dijkstra' :: Ord a => Nodes a -> UnvisitedNodes a -> Maybe (a, Int) -> a -> Maybe Int
dijkstra' _ _ Nothing _ = Nothing
dijkstra' nodes unvisitedNodes (Just (currentNode, currentDistance)) targetNode
    | currentNode == targetNode = Just currentDistance
    | otherwise = 
        let unvisitedNodes' = updateUnvisited nodes currentDistance currentNode unvisitedNodes
        in  dijkstraStep nodes targetNode unvisitedNodes'

dijkstraStep :: Ord a => Nodes a -> a -> UnvisitedNodes a -> Maybe Int
dijkstraStep input targetNode unvisitedNodes =
    let nextNode = smallestDistance unvisitedNodes
    in  dijkstra' input unvisitedNodes nextNode targetNode

updateUnvisited :: Ord a => Nodes a -> Int -> a -> UnvisitedNodes a -> UnvisitedNodes a
updateUnvisited nodes currentDistance currentNode unvisitedNodes = M.delete currentNode $ updateNeighbours nodes currentDistance unvisitedNodes currentNode

updateNeighbours :: Ord a => Nodes a -> Int -> UnvisitedNodes a -> a -> UnvisitedNodes a
updateNeighbours nodes currentDistance unvisitedNodes = foldl (updateNeighbour currentDistance) unvisitedNodes . M.toList . reachableNeighbours nodes

reachableNeighbours :: Ord a => Nodes a -> a -> DistanceMap a
reachableNeighbours input nodeName = case input M.! nodeName of (Node _ neighbours) -> neighbours

updateNeighbour :: Ord a => Int -> UnvisitedNodes a -> (a, Int) -> UnvisitedNodes a
updateNeighbour currentDistance unvisitedNodes (key, distance) =
    M.adjust (updateDistance (currentDistance + distance)) key unvisitedNodes

smallestDistance :: UnvisitedNodes a -> Maybe (a, Int)
smallestDistance = M.foldlWithKey minTentativeDistance Nothing

updateDistance :: Int -> Maybe Int -> Maybe Int
updateDistance d Nothing = Just d
updateDistance dNew (Just dOld) = Just (min dNew dOld)

minTentativeDistance :: Maybe (a, Int) -> a -> Maybe Int -> Maybe (a, Int)
minTentativeDistance prev _ Nothing = prev
minTentativeDistance Nothing key (Just tentativeDistance) = Just (key, tentativeDistance)
minTentativeDistance prev@(Just (_, prevDistance)) key (Just tentativeDistance)
    | tentativeDistance < prevDistance = Just (key, tentativeDistance)
    | otherwise = prev
    
memoize :: Ord a => M.Map a b -> a -> (b, M.Map a b) -> (b, M.Map a b)
memoize cache key f = 
    case M.lookup key cache of
        Just x -> (x, cache)
        Nothing ->
            let (result, cache') = f
            in  (result, M.insert key result cache')

groupByCount :: (Ord a) => [a] -> M.Map a Int
groupByCount = M.fromListWith (+) . map (\x -> (x,1))

toPair :: [a] -> (a, a)
toPair [a,b] = (a,b)
toPair xs = error $ "Expected two items in input but got " ++ show (length xs)