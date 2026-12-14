{-# LANGUAGE BangPatterns #-}
module Lib (astar, toPair, groupByCount, memoize, dijkstra, textToCoordMap, Coord, addCoords, subtractCoords, mulCoord, Direction(..), move, rotateRight, rotateLeft, reverseDir) where

import qualified Data.Map as M
import qualified Data.IntPSQ as Q
import qualified Data.IntMap.Strict as IM
import Data.Bits ((.|.), (.&.), Bits (unsafeShiftL))
import qualified Data.HashMap.Strict as HM
import Data.Hashable (Hashable)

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

data St a = St !(HM.HashMap a Int) !Int !(IM.IntMap Int) !(Q.IntPSQ Int a)

astar :: (Hashable a)
      => (a -> [(a, Int)])   -- neighbours, generated on demand
      -> (a -> Int)          -- heuristic
      -> (a -> Bool)         -- goal test
      -> a -> Maybe Int
astar next h isGoal start =
  go (St (HM.singleton start 0) 1 (IM.singleton 0 0) (Q.singleton 0 (prio (h start) 0) start))
  where
    prio f g = (f `unsafeShiftL` 32) .|. (0xFFFFFFFF - g)
    gOf p    = 0xFFFFFFFF - (p .&. 0xFFFFFFFF)   -- use in place of p .&. 0xFFFFFFFF

    go (St ids n best open) = case Q.minView open of
      Nothing -> Nothing
      Just (_, p, cur, open')
        | isGoal cur -> Just g
        | otherwise  -> go (foldl' (relax g) (St ids n best open') (next cur))
        where g = gOf p

    relax g st@(St ids n best open) (k, w) =
      case HM.lookup k ids of
        Nothing -> St (HM.insert k n ids) (n + 1) (IM.insert n new best)
                      (Q.insert n (prio (new + h k) new) k open)
        Just i
          | IM.findWithDefault maxBound i best <= new -> st
          | otherwise -> St ids n (IM.insert i new best)
                            (Q.insert i (prio (new + h k) new) k open)
      where !new = g + w

dijkstra :: Hashable a => (a -> [(a, Int)]) -> (a -> Bool) -> a -> Maybe Int
dijkstra graph start target = astar graph (const 0) start target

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