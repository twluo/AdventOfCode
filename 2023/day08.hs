import Data.List.Split
import Data.List
import Data.Char
import Data.Function
import qualified Data.Map as Map

type Graph = Map.Map String (String, String)

processInput :: [String] -> (String, [(String, (String, String))])
processInput (rawInstruction:_:rawMap) = (rawInstruction, nodeList)
    where
        nodeList = processNode <$> rawMap

processNode :: String -> (String, (String, String))
processNode input = (root, (left, right))
    where
        (root:rest) = splitOn " = " input
        (left:right:_) = splitOn ", " (drop 1 $ init $ head rest)

getNextNode :: Graph -> String -> Char -> String
getNextNode graph currNode direction 
    | direction == 'L' = leftNode
    | direction == 'R' = rightNode
    where
        Just (leftNode, rightNode) = Map.lookup currNode graph

---- Part 1 ----

findNumSteps :: String -> Graph -> String -> String -> Int
findNumSteps _ _ "ZZZ" _ = 0
findNumSteps instruction graph currNode "" = findNumSteps instruction graph currNode instruction
findNumSteps instruction graph currNode (p:rest) = 1 + findNumSteps instruction graph nextNode rest
    where
        nextNode = getNextNode graph currNode p

solve1 :: [String] -> Int
solve1 input = findNumSteps instruction (Map.fromList nodeList) "AAA" instruction
    where
        (instruction, nodeList) = processInput input

---- Part 2 ----

findNumStepsV2 :: String -> Graph -> String -> String -> Int -> (Int, String, String)
findNumStepsV2 instruction graph currNode (p:rest) 0 = findNumStepsV2 instruction graph nextNode rest 1
    where
        nextNode = getNextNode graph currNode p
findNumStepsV2 _ _ last@(_:_:'Z':_) remPath acc = (acc, remPath, last)
findNumStepsV2 instruction graph currNode "" acc = findNumStepsV2 instruction graph currNode instruction acc
findNumStepsV2 instruction graph currNode (p:rest) acc = findNumStepsV2 instruction graph nextNode rest (acc + 1)
    where
        nextNode = getNextNode graph currNode p

lcmm :: [Int] -> Int
lcmm [] = 1
lcmm (x:xs) = lcm x (lcmm xs)

solve2 :: [String] -> Int
solve2 input = lcmm numOfSteps
    where
        (instruction, nodeList) = processInput input
        graph = Map.fromList nodeList
        startNodes = filter (\(x:y:z:_) -> z == 'A') (fst <$> nodeList)
        numOfSteps = map (\(x,_,_) -> x) (map (\x -> findNumStepsV2 instruction (Map.fromList nodeList) x instruction 0) startNodes)

main = do
    rawInput <- readFile "day08.txt"
    let input = (splitOn "\r\n" rawInput)
    print $ solve1 input
    print $ solve2 input
    {--
    The below is my debuggin to find out that the number of steps it take to go from _:_:A to _:_:Z is the same as _:_:Z to _:_:Z
    Additionally that number of steps is always a multiple of the length of the instruction
    So it's a perfect cycle and we just need to find the LCM of the number of steps for each input

    let (instruction, nodeList) = processInput input
    let startNodes = filter (\(x:y:z:_) -> z == 'A') (fst <$> nodeList)
    print $ length instruction
    print $ startNodes
    let endResult = (map (\x -> findNumStepsV2 instruction (Map.fromList nodeList) x instruction 0) startNodes)
    print $ endResult
    let newInput = map (\(_, _, x) -> x) endResult
    let secondGen = (map (\x -> findNumStepsV2 instruction (Map.fromList nodeList) x instruction 0) newInput)
    print $ secondGen
    --}