import Data.List.Split
import Data.List
import Data.Char
import Data.Function
import Data.Ix

type Direction = Char
type Shape = Char
type Coord = (Int, Int)
type Graph = [String]
type Cell = (Coord, Direction)

findStart :: Graph -> Coord -> Coord
findStart [] (x, y) = (-1, -1)
findStart (('S':_):_) (x, y) = (x, y)
findStart ((_:rest):otherRest) (x, y) = findStart (rest:otherRest) ((x + 1), y)
findStart ([]:otherRest) (x, y) = findStart otherRest (0, (y + 1))

findNextCoord :: Graph -> Coord -> Direction -> Coord
findNextCoord graph (x, y) 'N' = (x, y - 1)
findNextCoord graph (x, y) 'S' = (x, y + 1)
findNextCoord graph (x, y) 'W' = (x - 1, y)
findNextCoord graph (x, y) 'E' = (x + 1, y)

findNextDirection :: Shape -> Direction -> Direction
findNextDirection '|' 'N' = 'N'
findNextDirection '|' 'S' = 'S'
findNextDirection '-' 'E' = 'E'
findNextDirection '-' 'W' = 'W'
findNextDirection 'L' 'S' = 'E'
findNextDirection 'L' 'W' = 'N'
findNextDirection 'J' 'S' = 'W'
findNextDirection 'J' 'E' = 'N'
findNextDirection '7' 'N' = 'W'
findNextDirection '7' 'E' = 'S'
findNextDirection 'F' 'N' = 'E'
findNextDirection 'F' 'W' = 'S'
findNextDirection _ _ = 'X'

findNextRoomFromStart :: Graph -> Coord -> (Cell, Cell)
findNextRoomFromStart graph (x, y)= (paths!!0, paths!!1)
    where
        paths = filter (\((coordX, coordY), direction) -> findNextDirection (graph!!coordY!!coordX) direction /= 'X') $ getValidNeighbors $ map (\dir -> (findNextCoord graph (x, y) dir, dir)) ['N', 'S', 'E', 'W'] 
        (maxX, maxY) = (length $ head graph, length graph)
        getValidNeighbors potentialNeighbors = filter (\((x, y),_) -> and [inRange (0, maxX - 1) x, inRange (0, maxY - 1) y]) potentialNeighbors

findNextRoom :: Graph -> Cell -> Cell
findNextRoom graph ((x, y), direction) = (findNextCoord graph (x, y) nextDirection, nextDirection)
    where
        roomShape = graph!!y!!x
        nextDirection = findNextDirection roomShape direction

findFarthestRoomDistance :: Graph -> (Cell, Cell) -> Int
findFarthestRoomDistance graph (fstRoom, sndRoom) 
    | ((fst fstRoom) == (fst sndRoom)) = 1
    | otherwise = 1 + findFarthestRoomDistance graph (findNextRoom graph fstRoom, findNextRoom graph sndRoom)

solve1 :: [String] -> Int
solve1 input = findFarthestRoomDistance input $ findNextRoomFromStart input (findStart input (0, 0))

---- Part 2 ----

sortCoords :: Coord -> Coord -> Ordering
sortCoords (x1, y1) (x2, y2)
    | y1 < y2 = LT
    | y1 > y2 = GT
    | y1 == y2 = compare x1 x2

findBoundaries :: Graph -> (Cell, Cell) -> [Coord] -> [Coord]
findBoundaries graph (fstRoom, sndRoom) acc
    | ((fst fstRoom) == (fst sndRoom)) = acc ++ [(fst fstRoom)]
    | otherwise = findBoundaries graph (findNextRoom graph fstRoom, findNextRoom graph sndRoom) (acc ++ [(fst fstRoom), (fst sndRoom)])

getCoordList :: Graph -> [[Coord]]
getCoordList graph = map (\y -> map (\x -> (x, y)) [0..maxX]) [0..maxY]
    where
        maxX = (length $ head graph) - 1
        maxY = (length graph) - 1

renderBoundaryMap :: Graph -> [[Coord]] -> [Coord] -> String -> [String] -> [String]
renderBoundaryMap graph [] _ xAcc yAcc = yAcc
renderBoundaryMap graph ([]:rest) boundaries xAcc yAcc = renderBoundaryMap graph rest boundaries "" (yAcc ++ [xAcc])
renderBoundaryMap graph ((currCoord:xRest):yRest) [] xAcc yAcc = renderBoundaryMap graph (xRest:yRest) [] (xAcc ++ ".") yAcc
renderBoundaryMap graph ((currCoord@(x, y):xRest):yRest) (lowestBoundary:boundaryRest) xAcc yAcc
    | currCoord == lowestBoundary = renderBoundaryMap graph (xRest:yRest) boundaryRest (xAcc ++ [graph!!y!!x]) yAcc
    | otherwise = renderBoundaryMap graph (xRest:yRest) (lowestBoundary:boundaryRest) (xAcc ++ ".") yAcc

getStartShape :: Graph -> Coord -> Shape
getStartShape graph startCoord
    | (dir1 == 'N') && (dir2 == 'S') = '|'
    | (dir1 == 'E') && (dir2 == 'W') = '-'
    | (dir1 == 'N') && (dir2 == 'E') = 'L'
    | (dir1 == 'N') && (dir2 == 'W') = 'J'
    | (dir1 == 'S') && (dir2 == 'W') = '7'
    | (dir1 == 'S') && (dir2 == 'E') = 'F'
    where
        ((_, dir1), (_, dir2)) = findNextRoomFromStart graph startCoord

renderFilledMap :: Graph -> [[Coord]] -> [Coord] -> Shape -> Bool -> String -> [String] -> [String]
renderFilledMap graph [] _ _ _ _ yAcc = yAcc
renderFilledMap graph ([]:rest) boundaries _ _ xAcc yAcc = renderFilledMap graph rest boundaries '.' False "" (yAcc ++ [xAcc])
renderFilledMap graph ((_:xRest):yRest) [] _ True xAcc yAcc = renderFilledMap graph (xRest:yRest) [] '.' True (xAcc ++ "1") yAcc
renderFilledMap graph ((_:xRest):yRest) [] _ False xAcc yAcc = renderFilledMap graph (xRest:yRest) [] '.' False (xAcc ++ "0") yAcc
renderFilledMap graph ((currCoord@(x, y):xRest):yRest) (lowestBoundary:boundaryRest) lastShape penStatus xAcc yAcc
    | (currCoord == lowestBoundary) && (currShape == '|') = renderFilledMap graph (xRest:yRest) boundaryRest lastShape (not penStatus) (xAcc ++ [currShape]) yAcc
    | (currCoord == lowestBoundary) && (currShape == '-') = renderFilledMap graph (xRest:yRest) boundaryRest lastShape penStatus (xAcc ++ [currShape]) yAcc
    | (currCoord == lowestBoundary) && (currShape == '7') && (lastShape == 'L') = renderFilledMap graph (xRest:yRest) boundaryRest lastShape (not penStatus) (xAcc ++ [currShape]) yAcc
    | (currCoord == lowestBoundary) && (currShape == 'J') && (lastShape == 'F') = renderFilledMap graph (xRest:yRest) boundaryRest lastShape (not penStatus) (xAcc ++ [currShape]) yAcc
    | (currCoord == lowestBoundary) && (currShape == 'S') && (lastShape == 'L') && (startShape == '7') = renderFilledMap graph (xRest:yRest) boundaryRest lastShape (not penStatus) (xAcc ++ [currShape]) yAcc
    | (currCoord == lowestBoundary) && (currShape == 'S') && (lastShape == 'F') && (startShape == 'J') = renderFilledMap graph (xRest:yRest) boundaryRest lastShape (not penStatus) (xAcc ++ [currShape]) yAcc
    -- | (currCoord == lowestBoundary) && (currShape == 'S') && (graph!!(snd $ head xRest)!!(fst $ head xRest) == '-') = renderFilledMap graph (xRest:yRest) boundaryRest lastShape (not penStatus) (xAcc ++ [currShape]) yAcc
    | (currCoord == lowestBoundary) = renderFilledMap graph (xRest:yRest) boundaryRest currShape penStatus (xAcc ++ [currShape]) yAcc
    | penStatus = renderFilledMap graph (xRest:yRest) (lowestBoundary:boundaryRest) lastShape penStatus (xAcc ++ "1") yAcc
    | otherwise = renderFilledMap graph (xRest:yRest) (lowestBoundary:boundaryRest) lastShape penStatus (xAcc ++ "0") yAcc
        where
            currShape = graph!!y!!x
            startShape = getStartShape graph currCoord

solve2 :: [String] -> Int
solve2 input = length $ filter (\x -> x == '1') (concat paintedMap)
    where
        coordList = (getCoordList input) 
        boundaries = (sortBy sortCoords $ findBoundaries input (findNextRoomFromStart input (findStart input (0, 0))) [findStart input (0, 0)])
        paintedMap = renderFilledMap input coordList boundaries '.' False "" []

main = do
    rawInput <- readFile "day10.txt"
    let input = (splitOn "\r\n" rawInput)
    print $ solve1 input
    print $ solve2 input