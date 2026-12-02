import Data.List.Split
import Data.List
import Data.Char
import Data.Function

--- Part 1 ---

processInput :: [String] -> ([Int], [Int])
processInput (rawTime:rawDistance:rest) = (time, distance)
    where
        time = (map (read::String->Int)) $ filter (\x -> x /= "") $ splitOn " " (head $ drop 1 (splitOn ": " rawTime))
        distance = (map (read::String->Int)) $ filter (\x -> x /= "") $ splitOn " " (head $ drop 1 (splitOn ": " rawDistance))

findWays :: Int -> Int -> Int
findWays time distance = length $ filter (\x -> x > distance) $ (map (\x -> x * (time - x))) [0 .. time]

findAllWays :: [Int] -> [Int] -> [Int]
findAllWays [] [] = []
findAllWays (time:rt) (dist:dt) = (findWays time dist):(findAllWays rt dt) 

solve1 :: [String] -> Int
solve1 input = product possibleSolutions
    where
        (time, distance) = processInput input
        possibleSolutions = findAllWays time distance

--- Part 2 ----

processInputV2 :: [String] -> (Int, Int)
processInputV2 (rawTime:rawDistance:rest) = (time, distance)
    where
        time = (read::String->Int) $ concat $ filter (\x -> x /= "") $ splitOn " " (head $ drop 1 (splitOn ": " rawTime))
        distance = (read::String->Int) $ concat $ filter (\x -> x /= "") $ splitOn " " (head $ drop 1 (splitOn ": " rawDistance))

solve2 :: [String] -> Int
solve2 input = possibleSolutions
    where
        (time, distance) = processInputV2 input
        possibleSolutions = findWays time distance

main = do
    rawInput <- readFile "day06.txt"
    let input = (splitOn "\r\n" rawInput)
    print $ solve1 input
    print $ solve2 input