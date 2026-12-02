import Data.List.Split
import Data.List

getDiff :: String -> String -> Int
getDiff "" "" = 0
getDiff (x:xrest) (y:yrest)
    | x == y = getDiff xrest yrest
    | otherwise = 1 + getDiff xrest yrest

checkForMirror :: String -> Int -> Int
checkForMirror input divider = getDiff left right
    where
        hasToFlip = divider > div (length $ input) 2
        input' = if hasToFlip then reverse input else input
        divider' = if hasToFlip then (length $ input) - divider else divider
        left = take divider' input'
        right = reverse $ take divider' $ drop divider' input'

getReflectionPoint1D :: [String] -> Int -> Int -> Int
getReflectionPoint1D inputs divider numOfMistakes
    | divider == (length $ head $ inputs) = -1
    | numOfMistakes == (sum $ map (\x -> checkForMirror x divider) inputs) = divider
    | otherwise = getReflectionPoint1D inputs (divider + 1) numOfMistakes

getReflectionPoint2D :: [String] -> Int -> (Int, Int)
getReflectionPoint2D inputs numOfMistakes
    | colReflection /= -1 = (0, colReflection)
    | rowReflection /= -1 = (rowReflection, 0)
    | otherwise = (0, 0)
    where
        colReflection = getReflectionPoint1D inputs 1 numOfMistakes
        rowReflection = getReflectionPoint1D (transpose inputs) 1 numOfMistakes

solve1 :: [[String]] -> Int
solve1 inputs = getSumOfReflections reflectionPoints
    where
        reflectionPoints = map (\x -> getReflectionPoint2D x 0) inputs
        getSumOfReflections [] = 0
        getSumOfReflections ((x1, y1):xs) = (x1 * 100 + y1) + getSumOfReflections xs

solve2 :: [[String]] -> Int
solve2 inputs = getSumOfReflections reflectionPoints
    where
        reflectionPoints = map (\x -> getReflectionPoint2D x 1) inputs
        getSumOfReflections [] = 0
        getSumOfReflections ((x1, y1):xs) = (x1 * 100 + y1) + getSumOfReflections xs


main = do
    rawInput <- readFile "day13.txt"
    let input = (splitOn "\r\n\r\n" rawInput)
    let inputs = map (\x -> splitOn "\r\n" x) input
    print $ solve1 inputs
    print $ solve2 inputs
