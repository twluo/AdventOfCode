import Data.List.Split
import Data.List
import Data.Char

parseLine :: String -> Int -> (Int, Int, Int, Int) -> (Int, Int, Int, Int)
parseLine "" acc (id, red, green, blue) = (id, red, green, blue)
parseLine input@(x:xs) acc (id, red, green, blue)
    | isDigit x = parseLine xs (acc * 10 + digitToInt x) (id, red, green, blue)
    | x == ':' = parseLine xs 0 (acc, red, green, blue)
    | "red" `isPrefixOf` input = parseLine (drop 3 input) 0 (id, (max acc red), green, blue)
    | "green" `isPrefixOf` input = parseLine (drop 5 input) 0 (id, red, (max acc green), blue)
    | "blue" `isPrefixOf` input = parseLine (drop 4 input) 0 (id, red, green, (max acc blue))
    | otherwise = parseLine xs acc (id, red, green, blue)

isBagValid :: (Int, Int, Int, Int) -> (Int, Int, Int) -> Bool
isBagValid (_, red, green, blue) (refRed, refGreen, refBlue)
    | red > refRed = False
    | green > refGreen = False
    | blue > refBlue = False
    | otherwise = True

solve1 :: [(Int, Int, Int, Int)] -> Int
solve1 input = sum ((\(i,r,g,b) -> i) <$> filter (\x -> isBagValid x reference) input)
    where
        reference = (12, 13, 14)

solve2:: [(Int, Int, Int, Int)] -> Int
solve2 input = sum ((\(_,r,g,b) -> r * g * b) <$> input)

main = do
    rawInput <- readFile "day02.txt"
    let input = (splitOn "\r\n" rawInput)
    let parsedInput = map (\x -> parseLine x 0 (0, 0, 0, 0)) input
    print $ solve1 parsedInput
    print $ solve2 parsedInput