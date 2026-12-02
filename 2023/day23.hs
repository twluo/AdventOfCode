import Data.List.Split
import Data.List
import Data.Char
import qualified Data.Set as S
import qualified Data.Map as M
import Debug.Trace

type Graph = [String]
type Coord = (Int, Int)
type Dir = Char
type Visited = S.Set Coord
type Cost = Int

findSinglePoint :: String -> Int
findSinglePoint (x:xs) = if x == '.' then 0 else 1 + findSinglePoint xs

getNextCoord :: Graph -> Coord -> Dir -> Coord
getNextCoord graph (x, y) 'U' = if y == 0 then (-1, -1) else (x, y - 1)
getNextCoord graph (x, y) 'D' = if y == ((length $ graph) - 1) then (-1, -1) else (x, y + 1)
getNextCoord graph (x, y) 'L' = if x == 0 then (-1, -1) else (x - 1, y)
getNextCoord graph (x, y) 'R' = if x == ((length $ head $ graph) - 1) then (-1, -1) else (x + 1, y)

getNeighborsV1 :: Graph -> Coord -> [Coord]
getNeighborsV1 graph (x, y)
    | graph!!y!!x == '.' = neighbors
    | graph!!y!!x == '>' = [getNextCoord graph (x, y) 'R']
    | graph!!y!!x == '<' = [getNextCoord graph (x, y) 'L']
    | graph!!y!!x == '^' = [getNextCoord graph (x, y) 'U']
    | graph!!y!!x == 'v' = [getNextCoord graph (x, y) 'D']
    where
        potentialNeighbors = filter (/= (-1, -1)) $ map (\dir -> getNextCoord graph (x, y) dir) "UDLR"
        neighbors = filter (\(x', y') -> graph!!y'!!x' /= '#') potentialNeighbors

getLongestPath :: Graph -> (Graph -> Coord -> [Coord]) -> [(Coord, Cost, Visited)] -> Coord -> Int -> Int
getLongestPath graph getNeighbors [] endCoord acc = acc
getLongestPath graph getNeighbors ((currCoord, currCost, currVisited):rest) endCoord acc
    | endCoord == currCoord = getLongestPath graph getNeighbors (rest ++ nextNeighbors) endCoord currCost
    | S.member currCoord currVisited = getLongestPath graph getNeighbors rest endCoord acc
    | otherwise = getLongestPath graph getNeighbors (rest ++ nextNeighbors) endCoord acc 
    where
        neighbors = getNeighbors graph currCoord
        newVisited = S.insert currCoord currVisited
        nextNeighbors = zip3 neighbors (replicate (length neighbors) (currCost + 1)) (replicate (length neighbors) newVisited)

solve1 :: [String] -> Int
solve1 input = getLongestPath input getNeighborsV1 [((1, 0), 0, S.empty)] (findSinglePoint $ last input, (length input) - 1) 0

--- Part 2 ---

type Cache = M.Map Coord Int

setUpCache :: Graph -> Cache
setUpCache graph = cache
    where
        cache = M.fromList [((x, y), getLongestPathToTarget cache graph (x, y)) | x <- [0 .. (length $ head graph) - 1], y <- [0 .. (length graph) - 1]]

getLongestPathToTarget :: Cache -> Graph -> Coord -> Int
getLongestPathToTarget cache graph coord 
    | coord == (findSinglePoint $ last graph, (length graph) - 1) = 0
    | otherwise = 1 + maximum costList
    where
        neighbors = getNeighborsV2 graph coord
        costList = map (\x -> cache M.! x) neighbors

getNeighborsV2 :: Graph -> Coord -> [Coord]
getNeighborsV2 graph (x, y) = neighbors
    where
        potentialNeighbors = filter (/= (-1, -1)) $ map (\dir -> getNextCoord graph (x, y) dir) "UDLR"
        neighbors = filter (\(x', y') -> graph!!y'!!x' /= '#') potentialNeighbors

main = do
    rawInput <- readFile "day23.txt"
    let input = (splitOn "\r\n" rawInput)
    print $ getLongestPath input getNeighborsV1 [((1, 0), 0, S.empty)] (findSinglePoint $ last input, (length input) - 1) 0
    --print $ getLongestPath input getNeighborsV2 [((1, 0), 0, S.empty)] (findSinglePoint $ last input, (length input) - 1) 0
    print $ setUpCache input