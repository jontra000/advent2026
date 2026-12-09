module P8 (run1, run2, inputLocation) where

data Input = Input String Int Int -- seed start length

run1 :: String -> String
run1 = solve1 . parse

run2 :: String -> String
run2 = solve2 . parse

inputLocation :: String
inputLocation = "inputs/input8"

parse :: String -> Input
parse = parseInput . lines

parseInput :: [String] -> Input
parseInput (seedStr:startStr:lengthStr:_) = Input (parseSeed seedStr) (parseVar startStr) (parseVar lengthStr)
parseInput e = error $ "Bad input: " ++ unlines e

parseSeed :: String -> String
parseSeed = last . words

parseVar :: String -> Int
parseVar = read . last . words

solve1 :: Input -> String
solve1 input@(Input seed _ _) = map (reverseLookup seed) (range input)

range :: Input -> [Int]
range (Input _ start passLength) = [start-1..start+passLength-2]

solve2 :: Input -> String
solve2 = solve1 . changeStart

changeStart :: Input -> Input
changeStart (Input seed start l) = Input seed (start + 100000000000000) l

reverseLookup :: String -> Int -> Char
reverseLookup s i
    | i' < 0 = error $ "s: (" ++ s ++ ") i: (" ++ show i ++ ") n: (" ++ show n ++ ") bucket: (" ++ show bucket ++ ") nextRegion: (" ++ show nextRegion ++ ") offset: (" ++ show offset ++ ")"
    | i' < length s = s !! i'
    | otherwise = reverseLookup s i'
    where n = i - length s
          bucket :: Int
          bucket = floor ((1 + sqrt (1 + 8 * fromIntegral n)) / 2)
          nextRegion = floor (( fromIntegral (bucket+1) * fromIntegral bucket) / 2)
          offset = nextRegion - n - 1
          i' = bucket + offset - 1