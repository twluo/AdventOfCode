import Data.List.Split
import Data.List
import Data.Char
import qualified Data.Map as M

type Operation = Char
type Value = Int
type Name = String
type Target = Char
type Destination = Name
type Instruction = (Operation, Target, Value, Destination)
type InstructionList = [Instruction]
type Workflows = M.Map Name InstructionList
type Part = M.Map Target Value
type Parts = [Part]

parseWorkflows :: String -> Workflows
parseWorkflows input = M.fromList $ parseInstructions <$> (splitOn "\r\n" input)

parseInstructions :: String -> (Name, InstructionList)
parseInstructions input = (name, instructionList)
    where
        name:rawInstructions = splitOn "{" (init input)
        instructions = splitOn "," $ head rawInstructions
        instructionList = parseInstruction <$> instructions

parseInstruction :: String -> Instruction
parseInstruction (x:'>':rest) = ('>', x, (read::String->Int) value, destination) where value:destination:_ = splitOn ":" rest
parseInstruction (x:'<':rest) = ('<', x, (read::String->Int) value, destination) where value:destination:_ = splitOn ":" rest
parseInstruction "A" = ('A', '0', 0, "A")
parseInstruction "R" = ('R', '0', 0, "R")
parseInstruction x = ('J', '0', 0, x)

parseParts :: String -> Parts
parseParts input = parsePart <$> (splitOn "\r\n" input)

parsePart :: String -> Part
parsePart (_:input) = M.fromList $ parseVariable <$> (splitOn "," (init input))

parseVariable :: String -> (Target, Value)
parseVariable (x:'=':rest) = (x, (read::String->Int) rest)

executeInstructions :: InstructionList -> Part -> Destination
executeInstructions [] part = ""
executeInstructions (('>', t, value, dest):rest) part
    | (part M.! t) > value = dest
    | otherwise = executeInstructions rest part
executeInstructions (('<', t, value, dest):rest) part
    | (part M.! t) < value = dest
    | otherwise = executeInstructions rest part
executeInstructions ((_, _, _, dest):rest) _ = dest

executeWorkflows :: Workflows -> Part -> Name -> Bool
executeWorkflows workflows part name 
    | destination == "A" = True
    | destination == "R" = False
    | otherwise          = executeWorkflows workflows part destination
    where 
        destination = executeInstructions (workflows M.! name) part

sumParts :: Part -> Int
sumParts part = sum $ M.elems part

solve1 :: [String] -> Int
solve1 input = sum $ map (\x -> if (executeWorkflows workflows x "in") then sumParts x else 0) parts
    where
        workflows = parseWorkflows $ head input
        parts = parseParts $ last input        

---- Part 2 ----

type Boundaries = (Int, Int)
type PartV2 = [Boundaries]

getPart :: Char -> Int
getPart 'x' = 0
getPart 'm' = 1
getPart 'a' = 2
getPart 's' = 3

changeMin :: PartV2 -> Target -> Int -> PartV2
changeMin part target potentialMin = (take targetPos part) ++ newPart ++ (drop (targetPos + 1) part)
    where
        targetPos = getPart target
        (minVal, maxVal) = part!!targetPos
        newPart = [(max minVal potentialMin, maxVal)]

changeMax :: PartV2 -> Target -> Int -> PartV2
changeMax part target potentialMax = (take targetPos part) ++ newPart ++ (drop (targetPos + 1) part)
    where
        targetPos = getPart target
        (minVal, maxVal) = part!!targetPos
        newPart = [(minVal, min maxVal potentialMax)]

executeInstructionV2 :: Instruction -> PartV2 -> (Destination, PartV2)
executeInstructionV2 ('>', t, value, dest) part = (dest, newPart)
    where
        newPart = changeMin part t value
executeInstructionV2 ('<', t, value, dest) part = (dest, newPart)
    where
        newPart = changeMax part t value
executeInstructionV2 (_, _, _, dest) part = (dest, part)

mergeParts :: PartV2 -> PartV2 -> PartV2
mergeParts [] [] = []
mergeParts ((-1, -1):xRest) ((y1, y2):yRest) = (y1, y2):(mergeParts xRest yRest)
mergeParts ((x1, x2):xRest) ((-1, -1):yRest) = (x1, x2):(mergeParts xRest yRest)
mergeParts ((x1, x2):xRest) ((y1, y2):yRest) = (if x1 == 1 then y1 else if y1 == 1 then x1 else min x1 y1, if x2 == 4000 then y2 else if y2 == 4000 then x2 else max x2 y2):(mergeParts xRest yRest)

traverseInstruction :: Workflows -> Destination -> PartV2 -> PartV2
traverseInstruction workflows [] part = part
traverseInstruction workflows dest part
    | dest == "A" = part
    | dest == "R" = replicate 4 (-1, -1)
    | otherwise = foldl mergeParts (replicate 4 (-1, -1)) parts
    where
        parts = map (\(x, y) -> traverseInstruction workflows x y) $ map (\x -> executeInstructionV2 x part) (workflows M.! dest)

main = do
    rawInput <- readFile "day19.txt"
    let input = (splitOn "\r\n\r\n" rawInput)
    print $ solve1 input