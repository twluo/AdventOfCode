import Data.List.Split
import Data.List
import Data.Char
import qualified Data.Set as S
import Debug.Trace

type Dir = Char
type Coord = (Int, Int)
type Graph = [String]
type Visited = S.Set (Coord)

getNextCoord :: Graph -> Coord -> Dir -> Coord
getNextCoord graph (x, y) 'U' = if y == 0 then (-1, -1) else (x, y - 1)
getNextCoord graph (x, y) 'D' = if y == ((length $ graph) - 1) then (-1, -1) else (x, y + 1)
getNextCoord graph (x, y) 'L' = if x == 0 then (-1, -1) else (x - 1, y)
getNextCoord graph (x, y) 'R' = if x == ((length $ head $ graph) - 1) then (-1, -1) else (x + 1, y)

getValue :: Graph -> Coord -> Char
getValue graph (x, y) = graph!!newY!!newX
    where
        newX = mod x (length $ head graph)
        newY = mod y (length graph)

getNeighbors :: Graph -> Coord -> [Coord]
getNeighbors graph coord = neighbors
    where
        potentialNeighbors = map (\x -> getNextCoord graph coord x) "UDLR"
        neighbors = filter (\(x, y) -> graph!!y!!x /= '#') potentialNeighbors

findStart :: Graph -> Coord -> Coord
findStart [] (x, y) = (-1, -1)
findStart (('S':_):_) (x, y) = (x, y)
findStart ((_:rest):otherRest) (x, y) = findStart (rest:otherRest) ((x + 1), y)
findStart ([]:otherRest) (x, y) = findStart otherRest (0, (y + 1))

findPlots:: Graph -> Coord -> [Coord] -> [Coord]
findPlots [] (x, y) acc = acc
findPlots (('O':rest):otherRest) (x, y) acc = findPlots (rest:otherRest) (x + 1, y) (acc ++ [(x, y)])
findPlots ((_:rest):otherRest) (x, y) acc = findPlots (rest:otherRest) ((x + 1), y) acc 
findPlots ([]:otherRest) (x, y) acc = findPlots otherRest (0, (y + 1)) acc

getReachablePlots :: Graph -> [(Coord, Int)] -> Int -> Visited -> [Coord] -> [(Coord)]
getReachablePlots graph [] _ visited acc = acc
getReachablePlots graph ((x, steps):rest) maxSteps visited acc
    | (maxSteps + 1) == steps = acc 
    | S.member x visited = getReachablePlots graph rest maxSteps newVisited acc
    | otherwise = getReachablePlots graph (rest ++ neighborsWithCost) maxSteps newVisited newAcc
    where
        neighbors = getNeighbors graph x
        unvisitedNeighbors = filter (\y -> not $ S.member y visited) neighbors 
        neighborsWithCost = zip unvisitedNeighbors (replicate (length unvisitedNeighbors) (steps + 1))
        newVisited = S.insert x visited
        newAcc = if mod steps 2 == 0 then acc ++ [x] else acc

solve1 :: [String] -> Int
solve1 input = length $ group $ sort $ getReachablePlots input [(findStart input (0, 0), 0)] 64 S.empty []

main = do
    rawInput <- readFile "day21.txt"
    let input = (splitOn "\r\n" rawInput)
    print $ solve1 input