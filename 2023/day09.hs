import Data.List.Split
import Data.List
import Data.Char
import Data.Function

findDiff :: [Int] -> [Int]
findDiff (y:[]) = []
findDiff (x:y:rest) = (y - x):(findDiff (y:rest))

findTotalDiff :: [Int] -> [[Int]] -> [[Int]]
findTotalDiff x acc
    | (length $ group x) == 1 = acc ++ [x]
    | otherwise = findTotalDiff (findDiff x) (acc ++ [x])

extrapolateNext :: [[Int]] -> Int
extrapolateNext [] = 0
extrapolateNext (x:rest) = (last x) + (extrapolateNext rest)

solve1 :: [String] -> Int
solve1 input = sum extrapolatedList
    where
        datasets = map (\x -> map (read::String->Int) x) (map (\x -> splitOn " " x) input)
        extrapolatedMidStepList = map (\x -> findTotalDiff x []) datasets
        extrapolatedList = map extrapolateNext extrapolatedMidStepList 

solve2 :: [String] -> Int
solve2 input = sum extrapolatedList
    where
        datasets = map (\x -> reverse $ map (read::String->Int) x) (map (\x -> splitOn " " x) input)
        extrapolatedMidStepList = map (\x -> findTotalDiff x []) datasets
        extrapolatedList = map extrapolateNext extrapolatedMidStepList 

main = do
    rawInput <- readFile "day09.txt"
    let input = (splitOn "\r\n" rawInput)
    print $ solve1 input
    print $ solve2 input