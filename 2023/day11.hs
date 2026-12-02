import Data.List.Split
import Data.List
import Data.Char
import Data.Function

type Image = [String]
type Coord = (Int, Int)
type Galaxy = Coord
type EmptySpaces = ([Int], [Int])

---- Unoptimized way
expandRow :: Image -> Image
expandRow [] = []
expandRow (x:xs)
    | emptySpace = x:x:(expandRow xs)
    | otherwise = x:(expandRow xs)
    where
        emptySpace = null (filter (\x -> x /= '.') x)

expandImage :: Image -> Image
expandImage image = transpose $ expandRow (transpose $ expandRow image)

--- optimized
findGalaxies :: Image -> Coord -> [Coord] -> [Coord]
findGalaxies [] (x, y) acc = acc
findGalaxies (('#':xRest):yRest) (x, y) acc = findGalaxies (xRest:yRest) ((x + 1), y) (acc ++ [(x, y)])
findGalaxies ((_:xRest):yRest) (x, y) acc = findGalaxies (xRest:yRest) ((x + 1), y) acc
findGalaxies ([]:yRest) (x, y) acc = findGalaxies yRest (0, (y + 1)) acc

getAllPairs :: [Coord] -> [(Coord, Coord)]
getAllPairs [x] = []
getAllPairs (x:xRest) = pairs ++ (getAllPairs xRest)
    where
        pairs = map (\z -> (x, z)) xRest

getDistance :: (Coord, Coord) -> Int
getDistance ((x1, y1), (x2, y2)) = (abs (x1 - x2)) + (abs (y1 - y2))

getEmptyRows :: Image -> Int -> [Int] -> [Int]
getEmptyRows [] _ acc = acc
getEmptyRows (x:xs) counter acc
    | emptySpace = getEmptyRows xs (counter + 1) (acc ++ [counter])
    | otherwise = getEmptyRows xs (counter + 1) acc
    where
        emptySpace = null (filter (\x -> x /= '.') x)

expandGalaxies :: [Galaxy] -> EmptySpaces -> Int -> Int -> Bool -> [Galaxy] -> [Galaxy]
expandGalaxies [] (_, _) _ scale True acc = acc
expandGalaxies [] (_, emptyRowList) _ scale False acc = expandGalaxies (sortBy (compare `on` snd) acc) ([], emptyRowList) 0 scale True []
expandGalaxies galaxies@((x, y):rest) emptySpace@([], emptyRowList) counter scale False acc = expandGalaxies rest emptySpace counter scale False (acc ++ [((x + (counter * scale)), y)])
expandGalaxies galaxies@((x, y):rest) emptySpace@((emptyCol:colList), emptyRowList) counter scale False acc
    | x < emptyCol = expandGalaxies rest emptySpace counter scale False (acc ++ [((x + (counter * scale)), y)])
    | x > emptyCol = expandGalaxies galaxies (colList, emptyRowList) (counter + 1) scale False acc
expandGalaxies galaxies@((x, y):rest) emptySpace@(_, []) counter scale True acc = expandGalaxies rest emptySpace counter scale True (acc ++ [((x, y + (counter * scale)))])
expandGalaxies galaxies@((x, y):rest) emptySpace@(_, (emptyRow:emptyRowList)) counter scale True acc
    | y < emptyRow = expandGalaxies rest emptySpace counter scale True (acc ++ [(x, y + (counter * scale))])
    | y > emptyRow = expandGalaxies galaxies ([], emptyRowList) (counter + 1) scale True acc

solve1 :: [String] -> Int
solve1 input = sum $ getDistance <$> (getAllPairs $ expandedGalaxies)
    where
        galaxyList = findGalaxies input (0, 0) []
        expandedGalaxies = expandGalaxies (sortBy (compare `on` fst) galaxyList) (getEmptyRows (transpose input) 0 [], getEmptyRows input 0 []) 0 1 False []

solve2 :: [String] -> Int
solve2 input = sum $ getDistance <$> (getAllPairs $ expandedGalaxies)
    where
        galaxyList = findGalaxies input (0, 0) []
        expandedGalaxies = expandGalaxies (sortBy (compare `on` fst) galaxyList) (getEmptyRows (transpose input) 0 [], getEmptyRows input 0 []) 0 999999 False []

main = do
    rawInput <- readFile "day11.txt"
    let input = (splitOn "\r\n" rawInput)
    print $ solve1 input
    print $ solve2 input