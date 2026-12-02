import Data.List.Split
import Data.List
import Data.Char
import Data.Ix

type Coord = (Int, Int)
type Grid = [[Char]]

getNextCoord :: Grid -> Coord -> Coord
getNextCoord grid (currX, currY)
    | currY >= maxY - 1 && currX >= maxX - 1 = (-1, -1)
    | currX >= maxX - 1 = (0, currY + 1)
    | otherwise = (currX + 1, currY)
    where 
        (maxX, maxY) = (length $ head grid, length grid)

getValue :: Grid -> Coord -> Char
getValue grid (x, y) = grid!!y!!x

---- Part 1 Helpers -----

type Part = (Int, Bool)
type PartList = [Part]

isPart :: Grid -> Coord -> Bool
isPart grid (currX, currY) = not $ null neighborValue
    where
        (maxX, maxY) = (length $ head grid, length grid)
        neighborsOffset = [(-1,-1), (0, -1), (1, -1), (-1, 0), (1, 0), (-1, 1), (0, 1), (1, 1)]
        potentialNeighbors = (\(x, y) -> (currX + x, currY + y)) <$> neighborsOffset
        neighborsCoord = filter (\(x, y) -> and [inRange (0, maxX - 1) x, inRange (0, maxY - 1) y]) potentialNeighbors
        neighborValue = filter (\x -> (not $ isDigit x) && (x /= '.')) $ map (\x -> getValue grid x) neighborsCoord

getParts :: Grid -> Coord -> Part -> PartList -> PartList
getParts grid (-1, -1) currPart acc = acc ++ [currPart]
getParts grid currCoord (currPart, isPartFlag) partList
    | isDigit $ currCoordValue = getParts grid nextCoord (currPart * 10 + digitToInt currCoordValue, isPart grid currCoord || isPartFlag) partList
    | not (isDigit currCoordValue) && currPart /= 0 = getParts grid nextCoord (0, False) (partList ++ [(currPart, isPartFlag)])
    | otherwise = getParts grid nextCoord (0, False) partList
    where
        currCoordValue = getValue grid currCoord
        nextCoord = getNextCoord grid currCoord

solve1 :: Grid -> Int
solve1 grid = sum partList
    where
        fullPartList = getParts grid (0, 0) (0, False) []
        partList = map (\(x, y) -> x) (filter (\(x, y) -> y) fullPartList)

---- Part 2 Helpers ----

type Gear = (Int, Coord)
type GearList = [Gear]

sortGears (g1, (x1, y1)) (g2, (x2, y2))
    | x1 < x2 = GT
    | x1 > x2 = LT
    | x1 == x2 = compare y1 y2

isGear :: Grid -> Coord -> Coord
isGear grid (currX, currY) 
    | not $ null neighborValue = snd $ head neighborValue
    | otherwise = (-1, -1)
    where
        (maxX, maxY) = (length $ head grid, length grid)
        neighborsOffset = [(-1,-1), (0, -1), (1, -1), (-1, 0), (1, 0), (-1, 1), (0, 1), (1, 1)]
        potentialNeighbors = (\(x, y) -> (currX + x, currY + y)) <$> neighborsOffset
        neighborsCoord = filter (\(x, y) -> and [inRange (0, maxX - 1) x, inRange (0, maxY - 1) y]) potentialNeighbors
        neighborValue = filter (\(x, _) -> x == '*') $ (zip (map (\x -> getValue grid x) neighborsCoord) neighborsCoord)

getGear :: Grid -> Coord -> Gear -> GearList -> GearList
getGear grid (-1, -1) currGear acc = acc ++ [currGear]
getGear grid currCoord (currGear, currGearCoord@(currGearCoordX, currGearCoorY)) gearList
    | isDigit $ currCoordValue = getGear grid nextCoord (currGear * 10 + digitToInt currCoordValue, gearCoord) gearList
    | not (isDigit currCoordValue) && currGear /= 0 && currGearCoord /= (-1, -1) = getGear grid nextCoord (0, (-1, -1)) (gearList ++ [(currGear, currGearCoord)])
    | otherwise = getGear grid nextCoord (0, (-1, -1)) gearList
    where
        currCoordValue = getValue grid currCoord
        nextCoord = getNextCoord grid currCoord
        (potentialGearCoordX, potentialGearCoordY) = isGear grid currCoord
        gearCoord = ((max currGearCoordX potentialGearCoordX), (max currGearCoorY potentialGearCoordY))

getGearProdList :: GearList -> Coord -> Int -> [Int] -> [Int]
getGearProdList [] lastGearCoord gear acc = acc
getGearProdList ((gearNum, gearCoord):xs) lastGearCoord gear acc
    | sameGearCoord gearCoord lastGearCoord = getGearProdList xs lastGearCoord 1 (acc ++ [gear * gearNum])
    | otherwise = getGearProdList xs gearCoord gearNum acc
    where
        sameGearCoord (x1, y1) (x2, y2) = x1 == x2 && y1 == y2

solve2 :: Grid -> Int
solve2 grid = sum gearProdList
    where
        gearList = sortBy sortGears $ getGear grid (0, 0) (0, (-1, -1)) []
        (gear, gearCoord) = head gearList
        gearProdList = getGearProdList gearList (0, 0) 1 []

main = do
    rawInput <- readFile "day03.txt"
    let input = (splitOn "\r\n" rawInput)
    print $ solve1 input
    print $ solve2 input