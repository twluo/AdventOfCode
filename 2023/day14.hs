import Data.List.Split
import Data.List
import qualified Data.Map as M

type Cache = M.Map [String] [String]

shiftLeft :: String -> Int -> Int -> String
shiftLeft "" numOfRocks numOfSpaces = replicate numOfRocks 'O' ++ replicate numOfSpaces '.'
shiftLeft (x:xs) numOfRocks numOfSpaces
    | x == 'O' = shiftLeft xs (numOfRocks + 1) numOfSpaces
    | x == '.' = shiftLeft xs numOfRocks (numOfSpaces + 1)
    | x == '#' = replicate numOfRocks 'O' ++ replicate numOfSpaces '.' ++ "#" ++ shiftLeft xs 0 0

shiftUp :: [String] -> [String]
shiftUp x = transpose shifted
    where 
        shifted = map (\x -> shiftLeft x 0 0) (transpose x)

getLoad :: [String] -> Int -> Int
getLoad [] _ = 0
getLoad (row:rest) index = (index * (length $ filter (== 'O') row)) + (getLoad rest (index - 1))

solve1 :: [String] -> Int
solve1 input = getLoad (shiftUp input) (length $ input)

-- Part 2 --
-- Another find the cycle because the input is special problem T_T --
cycleOnce :: [String] -> [String]
cycleOnce input = eastShift
    where
        northShift = transpose $ map (\x -> shiftLeft x 0 0) (transpose input)
        westShift = map (\x -> shiftLeft x 0 0) northShift
        southShift = transpose $ map (\x -> reverse $ shiftLeft (reverse x) 0 0) (transpose westShift)
        eastShift = map (\x -> reverse $ shiftLeft (reverse x) 0 0) southShift

getCycle :: Cache -> [String] -> [[String]] -> [[String]]
getCycle cache input acc
    | M.member input cache = acc ++ [input]
    | otherwise = getCycle newCache cycledInput (acc ++ [input])
    where
        cycledInput = cycleOnce input
        newCache = M.insert input cycledInput cache

findRealCycle :: [[String]] -> [[String]]
findRealCycle [] = []
findRealCycle (x:xs)
    | x == (last xs) = reverse $ drop 1 $ reverse (x:xs)
    | otherwise = findRealCycle xs

solve2 :: [String] -> Int
solve2 input = getLoad (realCycle!!last) (length $ head realCycle)
    where
        cycle = getCycle M.empty input []
        realCycle = findRealCycle cycle
        lengthOfCycle = length $ realCycle
        startOffset = (length $ cycle) - lengthOfCycle
        last = (1000000000 - startOffset + 1) `mod` lengthOfCycle

main = do
    rawInput <- readFile "day14.txt"
    let input = (splitOn "\r\n" rawInput)
    print $ solve1 input
    print $ solve2 input
