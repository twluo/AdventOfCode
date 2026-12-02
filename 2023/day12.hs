import Data.List.Split
import Data.List
import Data.Char
import Data.Function
import qualified Data.Map as M

type Report = (String, [Int])
type Cache = M.Map (Report, Bool) Int

processInput :: [String] -> [Report]
processInput [] = []
processInput (x:xs) = (springList, groupList):(processInput xs)
    where
        springList:rawGroupList:_ = splitOn " " x
        groupList = map (read::String->Int) (splitOn "," rawGroupList)

getAllGroups :: [Int] -> [[Int]]
getAllGroups [] = [[]]
getAllGroups (x:xs) = (map (\z -> z:xs) [0 .. x]) ++ (getAllGroups xs)

createCache :: Report -> Cache
createCache (spring, group) = cache
    where 
        cache = M.fromList [(((s, g), flag), (getAllSolutions cache (s, g) flag)) | s <- tails spring, g <- getAllGroups group, flag <- [True, False]]

getAllSolutions :: Cache -> Report -> Bool -> Int
getAllSolutions cache ([], []) _ = 1
getAllSolutions cache ([], [0]) _ = 1
getAllSolutions cache ([], groupRest) _ = 0
getAllSolutions cache (('.':springRest), []) inGroup = cache M.! ((springRest, []), False)
getAllSolutions cache (('#':springRest), []) inGroup = 0
getAllSolutions cache (('?':springRest), []) inGroup = cache M.! ((springRest, []), False)
getAllSolutions cache (('.':springRest), (currGroup:groupRest)) inGroup
    | currGroup == 0 = cache M.! ((springRest, groupRest), False)
    | not inGroup    = cache M.! ((springRest, (currGroup:groupRest)), False)
    | otherwise      = 0
getAllSolutions cache (('#':springRest), (currGroup:groupRest)) inGroup
    | currGroup == 0 = 0
    | otherwise      = cache M.! ((springRest, ((currGroup - 1):groupRest)), True)
getAllSolutions cache (('?':springRest), (currGroup:groupRest)) inGroup
    | currGroup == 0 = cache M.! ((springRest, groupRest), False)
    | inGroup        = cache M.! ((springRest, ((currGroup - 1):groupRest)), True)
    | otherwise      = (cache M.! ((springRest, (currGroup:groupRest)), False)) + (cache M.! ((springRest, ((currGroup - 1):groupRest)), True))

solve1 :: [String] -> Int
solve1 input = sum numOfSolutions
    where
        parsedInput = processInput input
        numOfSolutions = map (\x -> getAllSolutions (createCache x) x False) parsedInput

processInputV2 :: [String] -> [Report]
processInputV2 [] = []
processInputV2 (x:xs) = (springList ++ '?':springList ++ '?':springList ++ '?':springList ++ '?':springList, groupList ++ groupList ++ groupList ++ groupList ++ groupList):(processInputV2 xs)
    where
        springList:rawGroupList:_ = splitOn " " x
        groupList = map (read::String->Int) (splitOn "," rawGroupList)

solve2 :: [String] -> Int
solve2 input = sum numOfSolutions
    where
        parsedInput = processInputV2 input
        numOfSolutions = map (\x -> getAllSolutions (createCache x) x False) parsedInput

main = do
    rawInput <- readFile "day12.txt"
    let input = (splitOn "\r\n" rawInput)
    print $ solve1 input
    print $ solve2 input
