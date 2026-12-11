module P9 (run1, run2, inputLocation) where

import qualified Data.Set as S
import qualified Data.Map as M
import Lib (textToCoordMap, Coord, Direction (DirRight, DirDown, DirLeft, DirUp), move)

data Trace = Vertical | Horizontal | DownRight | DownLeft | UpRight | UpLeft | Damaged deriving (Eq, Show)
data ConnectionState = Free | Connected | Blocked deriving (Eq, Show)
type Board =  M.Map Coord Trace

run1 :: String -> Int
run1 = solve1 . parse

run2 :: String -> Int
run2 = solve2 . parse

inputLocation :: String
inputLocation = "inputs/input9"

parse :: String -> M.Map Coord Trace
parse = parseMap . textToCoordMap

parseMap :: M.Map k Char -> M.Map k Trace
parseMap = M.map parseTrace . M.filter (/= '#')

parseTrace :: Char -> Trace
parseTrace '.' = Damaged
parseTrace '-' = Horizontal
parseTrace '|' = Vertical
parseTrace 'F' = DownRight
parseTrace '7' = DownLeft
parseTrace 'L' = UpRight
parseTrace 'J' = UpLeft
parseTrace c = error $ "Bad trace value: " ++ [c]

solve1 :: M.Map (Int, Int) Trace -> Int
solve1 = printTime . repairBoard

repairBoard :: (Num a, Num b, Ord a, Ord b) => M.Map (a, b) Trace -> M.Map (a, b) Trace
repairBoard board = repairBoard' (M.keysSet (M.filter (==Damaged) board)) board

repairBoard' :: (Num a, Num b, Ord a, Ord b) => S.Set (a, b) -> M.Map (a, b) Trace -> M.Map (a, b) Trace
repairBoard' toCheck board = case (S.minView toCheck) of
    Nothing -> board
    Just (nextCheck, toCheck') -> case tryRepair nextCheck board of
        Nothing -> repairBoard' toCheck' board
        Just repaired ->
            let board' = M.insert nextCheck repaired board
                newChecks = filter ((==Just Damaged) . (board M.!?)) $ neighbours nextCheck
            in  repairBoard' (S.union toCheck' (S.fromList newChecks)) board'

neighbours :: (Num a, Num b) => (a, b) -> [(a, b)]
neighbours (x,y) = [(x+1, y), (x-1,y), (x,y+1), (x,y-1)]

tryRepair :: (Ord a, Ord b, Num a, Num b) => (a, b) -> M.Map (a, b) Trace -> Maybe Trace
tryRepair c board = case states of
            [Connected, Connected, _, _] -> Just Horizontal
            [Connected, _, Connected, _] -> Just DownRight
            [Connected, _, _, Connected] -> Just UpRight
            [_, Connected, Connected, _] -> Just DownLeft
            [_, Connected, _, Connected] -> Just UpLeft
            [_, _, Connected, Connected] -> Just Vertical

            [_, _, Blocked, Blocked] -> Just Horizontal
            [_, Blocked, _, Blocked] -> Just DownRight
            [_, Blocked, Blocked, _] -> Just UpRight
            [Blocked, _, _, Blocked] -> Just DownLeft
            [Blocked, _, Blocked, _] -> Just UpLeft
            [Blocked, Blocked, _, _] -> Just Vertical
            _ -> Nothing
        
    where (right, left, down, up) = neighbourStates $ map (board M.!?) $ neighbours c
          states = [right, left, down, up]

neighbourStates :: [Maybe Trace] -> (ConnectionState, ConnectionState, ConnectionState, ConnectionState)
neighbourStates [right, left, down, up] = (rightState right, leftState left, downState down, upState up)
neighbourStates xs = error $ "Invalid number of neighbours: " ++ show (length xs)

rightState :: Maybe Trace -> ConnectionState
rightState = neighbourState [Horizontal, UpLeft, DownLeft]

leftState :: Maybe Trace -> ConnectionState
leftState = neighbourState [Horizontal, UpRight, DownRight]

downState :: Maybe Trace -> ConnectionState
downState = neighbourState [Vertical, UpLeft, UpRight]

upState :: Maybe Trace -> ConnectionState
upState = neighbourState [Vertical, DownLeft, DownRight]

neighbourState :: Foldable t => t Trace -> Maybe Trace -> ConnectionState
neighbourState _ Nothing = Blocked
neighbourState _ (Just Damaged) = Free
neighbourState connectors (Just state)
    | state `elem` connectors = Connected
    | otherwise = Blocked

printTime :: Board -> Int
printTime = sum . M.elems . M.mapWithKey printCost

printCost :: Coord -> Trace -> Int
printCost (x,y) v = (1 + 1000*x + y) * traceCost v

traceCost :: Num a => Trace -> a
traceCost Vertical = 2
traceCost Horizontal = 3
traceCost DownRight = 5
traceCost DownLeft = 7
traceCost UpRight = 11
traceCost UpLeft = 13
traceCost _ = 0

solve2 :: Board -> Int
solve2 = printTime . preventLoops . repairBoard -- assumes that solution can be found just by preventing loops

preventLoops :: Board -> Board
preventLoops b 
    | b == b' = b
    | otherwise = preventLoops $ repairBoard b'
        where b' = preventLoops' b

preventLoops' :: Board -> Board
preventLoops' b = M.mapWithKey (preventLoopNode b) b

preventLoopNode :: Board -> Coord -> Trace -> Trace
preventLoopNode board c Damaged =
    case connectedNeighbour board c of
        Nothing -> Damaged
        Just (connectedDir', blockedDir') ->
            let loopC = followSegment board c connectedDir'
            in  preventLoop c blockedDir' loopC
preventLoopNode _ _ x = x

followSegment :: Board -> Coord -> Direction -> Coord
followSegment board c dir =
    let c' = move dir c
        trace = board M.! c'
        nextDir' = nextDir trace dir
    in  case trace of
            Damaged -> c'
            _ -> followSegment board c' nextDir'

preventLoop :: Coord -> Direction -> Coord -> Trace
preventLoop c blockedDir' c' =
    case neighbourDir c c' of
        Nothing -> Damaged
        Just loopDir -> traceFromBlocked loopDir blockedDir'

traceFromBlocked :: Direction -> Direction -> Trace
traceFromBlocked DirUp DirLeft = DownRight
traceFromBlocked DirUp DirRight = DownLeft
traceFromBlocked DirUp DirDown = Horizontal
traceFromBlocked DirDown DirLeft = UpRight
traceFromBlocked DirDown DirRight = UpLeft
traceFromBlocked DirDown DirUp = Horizontal
traceFromBlocked DirLeft DirRight = Vertical
traceFromBlocked DirLeft DirUp = DownRight
traceFromBlocked DirLeft DirDown = UpRight
traceFromBlocked DirRight DirLeft = Vertical
traceFromBlocked DirRight DirUp = DownLeft
traceFromBlocked DirRight DirDown = UpLeft
traceFromBlocked a b = error $ "Bad trace from blocked: " ++ show (a,b)

connectedNeighbour :: Board -> Coord -> Maybe (Direction, Direction)
connectedNeighbour board x =
    let neighbourStates'@(a,b,c,d) = neighbourStates $ map (board M.!?) $ neighbours x
        statesList = [a,b,c,d]
    in  if Connected `elem` statesList && Blocked `elem` statesList
        then Just (connectedDir neighbourStates', blockedDir neighbourStates')
        else Nothing

connectedDir :: (ConnectionState, ConnectionState, ConnectionState, ConnectionState) -> Direction
connectedDir (Connected, _, _, _) = DirRight
connectedDir (_, Connected, _, _) = DirLeft
connectedDir (_, _, Connected, _) = DirDown
connectedDir _ = DirUp

blockedDir :: (ConnectionState, ConnectionState, ConnectionState, ConnectionState) -> Direction
blockedDir (Blocked, _, _, _) = DirRight
blockedDir (_, Blocked, _, _) = DirLeft
blockedDir (_, _, Blocked, _) = DirDown
blockedDir _ = DirUp

neighbourDir :: Coord -> Coord -> Maybe Direction
neighbourDir (x,y) (x',y') 
    | x' == x && y' == y-1 = Just DirUp
    | x' == x && y' == y+1 = Just DirDown
    | x' == x-1 && y' == y = Just DirLeft
    | x' == x+1 && y' == y = Just DirRight
    | otherwise = Nothing

nextDir :: Trace -> Direction -> Direction
nextDir Horizontal DirRight = DirRight
nextDir Horizontal DirLeft = DirLeft
nextDir Vertical DirDown = DirDown
nextDir Vertical DirUp = DirUp
nextDir UpLeft DirRight = DirUp
nextDir UpLeft DirDown = DirLeft
nextDir UpRight DirLeft = DirUp
nextDir UpRight DirDown = DirRight
nextDir DownLeft DirRight = DirDown
nextDir DownLeft DirUp = DirLeft
nextDir DownRight DirLeft = DirDown
nextDir DownRight DirUp = DirRight
nextDir trace dir = error $ "Bad trace/dir combo: " ++ show trace ++ " " ++ show dir