import Data.List.Split
import Data.List
import Data.Char
import qualified Data.Set as S
import qualified Data.Map as M

type Visited = S.Set (Coord, Dir)
type Coord = (Int, Int)
type Dir = Char
type RawGraph = [String]

getNextDir :: Dir -> Char -> Dir
getNextDir dir '.' = dir
getNextDir 'L' '\\' = 'U'
getNextDir 'D' '\\' = 'R'
getNextDir 'U' '\\' = 'L'
getNextDir 'R' '\\' = 'D'
getNextDir 'L' '/' = 'D'
getNextDir 'D' '/' = 'L'
getNextDir 'U' '/' = 'R'
getNextDir 'R' '/' = 'U'
getNextDir 'U' '|' = 'U'
getNextDir 'D' '|' = 'D'
getNextDir 'L' '-' = 'L'
getNextDir 'R' '-' = 'R'

getNextCoord :: [String] -> Coord -> Dir -> Coord
getNextCoord graph (x, y) 'U' = if y == 0 then (-1, -1) else (x, y - 1)
getNextCoord graph (x, y) 'D' = if y == ((length $ graph) - 1) then (-1, -1) else (x, y + 1)
getNextCoord graph (x, y) 'L' = if x == 0 then (-1, -1) else (x - 1, y)
getNextCoord graph (x, y) 'R' = if x == ((length $ head $ graph) - 1) then (-1, -1) else (x + 1, y)

getEnergizedCountV2 :: RawGraph -> [(Coord, Dir)] -> Visited -> Visited
getEnergizedCountV2 _ [] visited = visited
getEnergizedCountV2 rawGraph stack visited
    | S.member (last stack) visited = getEnergizedCountV2 rawGraph (init stack) visited
    | (x, y) == (-1, -1) = getEnergizedCountV2 rawGraph (init stack) visited
    | (currSymbol == '|' && (dir `elem` "LR")) = getEnergizedCountV2 rawGraph ((init stack) ++ [(upNode, 'U'), (downNode, 'D')]) (S.insert currNode visited)
    | (currSymbol == '-' && (dir `elem` "UD")) = getEnergizedCountV2 rawGraph ((init stack) ++ [(leftNode, 'L'), (rightNode, 'R')]) (S.insert currNode visited)
    | otherwise = getEnergizedCountV2 rawGraph ((init stack) ++ [(nextNode, nextDir)]) (S.insert currNode visited)
    where
        currNode@((x, y), dir) = last stack
        currSymbol = rawGraph!!y!!x
        [leftNode, rightNode, upNode, downNode] = map (\dir' -> getNextCoord rawGraph (x, y) dir') "LRUD"
        nextDir = getNextDir dir currSymbol
        nextNode = getNextCoord rawGraph (x, y) nextDir

solve1 :: [String] -> Int
solve1 input = length $ S.map (\(x, y) -> x) $ getEnergizedCountV2 input [((0, 0), 'R')] S.empty

solve2 :: [String] -> Int
solve2 input = maximum energizedCountList
    where
        northEdge = map (\x -> ((x, 0), 'D')) [0 .. (length $ head input) - 1]
        southEdge = map (\x -> ((x, (length $ input) - 1), 'U')) [0 .. (length $ head input) - 1]
        westEdge = map (\y -> ((0, y), 'R')) [0 .. (length $ input) - 1]
        eastEdge = map (\y -> (((length $ head input) - 1, y), 'L')) [0 .. (length $ input) - 1]
        energizedCountList = map (\z -> length $ S.map (\(x, y) -> x) z) (map (\x -> getEnergizedCountV2 input [x] S.empty) (northEdge ++ southEdge ++ westEdge ++ eastEdge))

main = do
    rawInput <- readFile "day16.txt"
    let input = (splitOn "\r\n" rawInput)
    print $ solve1 input
    print $ solve2 input