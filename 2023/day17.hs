import Data.List.Split
import Data.List
import Data.Char
import qualified Data.Map as M

type Key = (Coord, Dir)
type CostDict = M.Map Key Int
type Coord = (Int, Int)
type Dir = Char
type RawGraph = [String]
type CoordPQ = [(Key, Int)]

getNextCoord :: RawGraph -> Coord -> Dir -> Coord
getNextCoord graph (x, y) 'U' = if y == 0 then (-1, -1) else (x, y - 1)
getNextCoord graph (x, y) 'D' = if y == ((length $ graph) - 1) then (-1, -1) else (x, y + 1)
getNextCoord graph (x, y) 'L' = if x == 0 then (-1, -1) else (x - 1, y)
getNextCoord graph (x, y) 'R' = if x == ((length $ head $ graph) - 1) then (-1, -1) else (x + 1, y)

getNextThree :: RawGraph -> Coord -> Dir -> [((Coord, Dir), Int)]
getNextThree graph (x, y) dir = [(((x1, y1), dir), cost1), (((x2, y2), dir), cost2), (((x3, y3), dir), cost3)]
    where
        (x1, y1) = getNextCoord graph (x, y) dir
        cost1 = if ((x1, y1) == (-1, -1)) then 0 else (digitToInt $ graph!!y1!!x1)
        (x2, y2) = if ((x1, y1) == (-1, -1)) then (x1, y1) else getNextCoord graph (x1, y1) dir
        cost2 = if ((x2, y2) == (-1, -1)) then 0 else (digitToInt $ graph!!y2!!x2) + cost1
        (x3, y3) = if ((x2, y2) == (-1, -1)) then (x2, y2) else getNextCoord graph (x2, y2) dir
        cost3 = if ((x3, y3) == (-1, -1)) then 0 else (digitToInt $ graph!!y3!!x3) + cost2

getNextDir :: Dir -> [Dir]
getNextDir 'U' = "LR"
getNextDir 'D' = "LR"
getNextDir 'L' = "UD"
getNextDir 'R' = "UD"

getCost :: CostDict -> Key -> Int
getCost costDict coord =
    case M.lookup coord costDict of
        Nothing -> 99999
        Just x -> x

sortPQ :: CoordPQ -> CoordPQ
sortPQ pq =  sortBy sortDist pq
    where
        sortDist :: (Key, Int) -> (Key, Int) -> Ordering
        sortDist (_, cost1) (_, cost2)
            | cost1 < cost2 = LT
            | cost1 > cost2 = GT
            | cost1 == cost2 = EQ

--- Part 1 ---

getNeighbors :: RawGraph -> Coord -> Dir -> [(Key, Int)]
getNeighbors graph (x, y) dir = filter (\((coord, _), _) -> coord /= (-1, -1)) (concat $ map (\dir' -> getNextThree graph (x, y) dir') (getNextDir dir))
        
findAllCostsV1:: RawGraph -> CostDict -> CoordPQ -> CostDict
findAllCostsV1 graph costDict [] = costDict
findAllCostsV1 graph costDict (((coord, dir), cost):rest) = findAllCostsV1 graph newCostDict newPQ
    where
        newNeighbors = getNeighbors graph coord dir
        neighborsWithCost = map (\(x, y) -> (x, cost + y)) newNeighbors
        cheaperNeighbors = filter (\(key, cost') -> (cost' < (getCost costDict key))) neighborsWithCost
        newCostDict = M.union (M.fromList cheaperNeighbors) costDict
        newPQ = sortPQ (rest ++ cheaperNeighbors)

solve1 :: [String] -> Int
solve1 input = min (getCost costDict (botRight, 'R')) (getCost costDict (botRight, 'D'))
    where
        startPQ = [(((0, 0), 'R'), 0)] ++ (getNextThree input (0, 0) 'R')
        costDict = findAllCostsV1 input (M.fromList startPQ) startPQ
        botRight = ((length $ input) - 1, (length $ head input) - 1)

-- Part 2 -- 

getNextSet :: RawGraph -> Coord -> Dir -> Int -> Int -> Int -> Int -> [((Coord, Dir), Int)] -> [((Coord, Dir), Int)]
getNextSet graph coord dir cost counter minVal maxVal acc
    | coord == (-1, -1) = acc
    | counter > maxVal = acc
    | counter < minVal = getNextSet graph (x, y) dir newCost (counter + 1) minVal maxVal acc
    | otherwise = getNextSet graph (x, y) dir newCost (counter + 1) minVal maxVal (acc ++ [next])
    where
        (x, y) = getNextCoord graph coord dir
        currCost = if (x, y) == (-1, -1) then 0 else (digitToInt $ graph!!y!!x)
        newCost = cost + currCost
        next = (((x, y), dir), newCost)

getNeighborsV2 :: RawGraph -> Coord -> Dir -> [(Key, Int)]
getNeighborsV2 graph (x, y) dir = filter (\((coord, _), _) -> coord /= (-1, -1)) (concat $ map (\dir' -> getNextSet graph (x, y) dir' 0 1 4 10 []) (getNextDir dir))

findAllCostsV2:: RawGraph -> CostDict -> CoordPQ -> CostDict
findAllCostsV2 graph costDict [] = costDict
findAllCostsV2 graph costDict (((coord, dir), cost):rest) = findAllCostsV2 graph newCostDict newPQ
    where
        newNeighbors = getNeighborsV2 graph coord dir
        neighborsWithCost = map (\(x, y) -> (x, cost + y)) newNeighbors
        cheaperNeighbors = filter (\(key, cost') -> (cost' < (getCost costDict key))) neighborsWithCost
        newCostDict = M.union (M.fromList cheaperNeighbors) costDict
        newPQ = sortPQ (rest ++ cheaperNeighbors)

solve2 :: [String] -> Int
solve2 input = min (getCost costDict (botRight, 'R')) (getCost costDict (botRight, 'D'))
    where
        startPQ = [(((0, 0), 'R'), 0)] ++ (getNextSet input (0, 0) 'R' 0 1 4 10 [])
        costDict = findAllCostsV2 input (M.fromList startPQ) startPQ
        botRight = ((length $ input) - 1, (length $ head input) - 1)

main = do
    rawInput <- readFile "day17.txt"
    let input = (splitOn "\r\n" rawInput)
    print $ solve1 input
    print $ solve2 input
    


--- For Debugging ----
getPath :: PrevDict -> Key -> Coord -> [Coord]
getPath dict curr end 
    | currNode == end = [end]
    | otherwise = currNode:(getPath dict (dict M.! curr) end)
    where
        (currNode, _) = curr

drawPath :: [String] -> Coord -> [Coord] -> String -> [String]
drawPath [] _ _ _ = []
drawPath ([]:bigNext) (x, y) path acc = acc:(drawPath bigNext (0, y + 1) path "")
drawPath ((curr:next):bigNext) coord@(x, y) path acc
    | coord `elem` path = drawPath (next:bigNext) (x + 1, y) path (acc ++ "*")
    | otherwise = drawPath (next:bigNext) (x + 1, y) path (acc ++ [curr])

type PrevDict = M.Map Key Key
findAllPaths:: RawGraph -> CostDict -> PrevDict -> CoordPQ -> PrevDict
findAllPaths graph costDict prevDict [] = prevDict
findAllPaths graph costDict prevDict (((coord, dir), cost):rest) = findAllPaths graph newCostDict newPrevDict newPQ
    where
        newNeighbors = getNeighborsV2 graph coord dir
        neighborsWithCost = map (\(x, y) -> (x, cost + y)) newNeighbors
        cheaperNeighbors = filter (\(key, cost') -> (cost' < (getCost costDict key))) neighborsWithCost
        newCostDict = M.union (M.fromList cheaperNeighbors) costDict
        newPrevDict = M.union (M.fromList (map (\(key, _) -> (key, (coord, dir))) cheaperNeighbors)) prevDict
        newPQ = sortPQ (rest ++ cheaperNeighbors)
