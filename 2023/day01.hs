import Data.List.Split
import Data.List
import Data.Char

solve1 :: [String] -> Int
solve1 input = sum (map (\x -> (getFirstDigit x) * 10 + (getFirstDigit (reverse x))) input)
    where 
        getFirstDigit input@(x:xs)
            | input == "" = 0
            | isDigit x = digitToInt x
            | otherwise = getFirstDigit xs

solve2 :: [String] -> Int
solve2 input = sum (map (\x -> (getFirstDigit x) * 10 + (getFirstDigit (reverse x))) input)
    where 
        getFirstDigit input@(x:xs)
            | input == "" = 0
            | "one" `isPrefixOf` input = 1
            | "eno" `isPrefixOf` input = 1
            | "two" `isPrefixOf` input = 2
            | "owt" `isPrefixOf` input = 2
            | "three" `isPrefixOf` input = 3
            | "eerht" `isPrefixOf` input = 3
            | "four" `isPrefixOf` input = 4
            | "ruof" `isPrefixOf` input = 4
            | "five" `isPrefixOf` input = 5
            | "evif" `isPrefixOf` input = 5
            | "six" `isPrefixOf` input = 6
            | "xis" `isPrefixOf` input = 6
            | "seven" `isPrefixOf` input = 7
            | "neves" `isPrefixOf` input = 7
            | "eight" `isPrefixOf` input = 8
            | "thgie" `isPrefixOf` input = 8
            | "nine" `isPrefixOf` input = 9
            | "enin" `isPrefixOf` input = 9
            | isDigit x = digitToInt x
            | otherwise = getFirstDigit xs

main = do
    rawInput <- readFile "day01.txt"
    let input = (splitOn "\r\n" rawInput)
    print $ solve1 input
    print $ solve2 input