import Data.List.Split
import Data.List
import Data.Char
import qualified Data.Map as M

--- Part 1 ---

getHash :: String -> Int -> Int
getHash "" acc = acc
getHash (x:xs) acc = getHash xs newAcc
    where
        newAcc = (acc + (ord x)) * 17 `mod` (256)

solve1 :: [String] -> Int
solve1 input = sum hashList
    where
        hashList = map (\x -> getHash x 0) input

--- Part 2 ----

type Box = [(String, Int)]

insertToList :: Box -> (String, Int) -> Box
insertToList [] (key, value) = [(key, value)]
insertToList (curr@(currKey, _):xs) (key, value)
    | currKey == key = (key, value):xs
    | otherwise = curr:(insertToList xs (key, value))

deleteFromList :: Box  -> String -> Box
deleteFromList [] key= []
deleteFromList (curr@(currKey, _):xs) key
    | currKey == key = xs
    | otherwise = curr:(deleteFromList xs key)

runInstruction :: [Box] -> String -> String -> [Box] 
runInstruction boxes ('=':lens:_) label = (take hash boxes) ++ [newBox] ++ (drop (hash + 1) boxes)
    where
        hash = getHash label 0
        box = boxes!!hash
        newBox = insertToList box (label, digitToInt lens)
runInstruction boxes ('-':_) label = (take hash boxes) ++ [newBox] ++ (drop (hash + 1) boxes) 
    where
        hash = getHash label 0
        box = boxes!!hash
        newBox = deleteFromList box label
runInstruction boxes (x:xs) label = runInstruction boxes xs (label ++ [x])

runInstructions ::  [Box]  -> [String] -> [Box]
runInstructions boxes [] = boxes
runInstructions boxes (x:xs) = runInstructions (runInstruction boxes x "") xs 

getBoxFocusingPower :: Box -> Int
getBoxFocusingPower labels = sum $ map (\((_, x), y) -> x * y) (zip labels [1 .. length labels])

getFocusingPower :: [Box] -> Int
getFocusingPower boxes = sum $ map (\(x, y) -> x * y) (zip (getBoxFocusingPower <$> boxes) [1 .. length boxes])

solve2 :: [String] -> Int
solve2 input = getFocusingPower $ runInstructions (replicate 256 []) input 

main = do
    rawInput <- readFile "day15.txt"
    let input = (splitOn "," rawInput)
    print $ solve1 input
    print $ solve2 input