import Data.List.Split
import Data.List
import Data.Char

type ScratchCard = ([Int], [Int])

parseLine :: String -> ScratchCard
parseLine inputLine = (winningNumbers, potentialNumbers)
    where
        parsedInput = filter (\x -> x /= "") <$> (splitOn " " <$> splitOn " | " (head (drop 1 $ (splitOn ": " ) inputLine)))
        scratchCard = map (map (read::String->Int)) parsedInput
        winningNumbers = head scratchCard
        potentialNumbers = head (drop 1 scratchCard)

getNumOfWins :: ScratchCard -> Int
getNumOfWins (winningNumbers, potentialNumbers) = length $ filter (\x -> x `elem` potentialNumbers) winningNumbers

getPoints :: ScratchCard -> Int
getPoints scartchCard@(winningNumbers, potentialNumbers)
    | numOfWins == -1 = 0
    | otherwise = 2^numOfWins
    where
        numOfWins = (getNumOfWins scartchCard) - 1
        
solve1 :: [ScratchCard] -> Int
solve1 scratchCards = sum scratchCardPoints
    where
        scratchCardPoints = getPoints <$> scratchCards

--- Part 2 ---
type PointList = [Int]
type WinList = [Int]
type CountList = [Int]

getCount :: WinList -> CountList -> Int -> Int
getCount winList countList i
    | winCount == 0 = 1
    | otherwise = sum tempList + 1
    where
        winCount = winList!!i
        indeces = [(i + 1) .. (i + winCount)]
        tempList = map (\x -> countList!!((length winList) - x - 1)) indeces

-- Memoization --
-- Store the count of later numbers so we can use that and save calculations when calculating earlier numbers --
getCountAcc :: WinList -> CountList -> [Int] -> [Int]
getCountAcc winList countList [] = countList
getCountAcc winList countList (i:xs) = getCountAcc winList newCountList xs
    where
        count = getCount winList countList i
        newCountList = countList ++ [count]

getPointsV2 :: WinList -> [Int] -> [Int] -> [Int]
getPointsV2 winList [] acc = acc
getPointsV2 winList (index:xs) acc = getPointsV2 winList newXs newAcc
    where
        expandedIndeces = [(index + 1) .. (winList!!index + index)]
        newXs = sort (xs ++ expandedIndeces)
        newAcc = acc ++ [index]



solve2 :: [ScratchCard] -> Int
solve2 scratchCards = sum $ getCountAcc winList [] (reverse [0..((length scratchCards) - 1)])
    where
        winList = getNumOfWins <$> scratchCards

main = do
    rawInput <- readFile "day04.txt"
    let input = parseLine <$> (splitOn "\r\n" rawInput)
    print $ solve1 input
    print $ solve2 input