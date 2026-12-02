import Data.List.Split
import Data.List
import Data.Char
import qualified Data.Set as S
import qualified Data.Map as M
import Debug.Trace

type Row = [Float]
type Matrix = [Row]

data Vector = 
      Vector2 Float Float
    | Vetor3 Float Float Float
    deriving (Show, Eq, Ord)

type Hailstone = (Vector, Vector)

getVector2 :: String -> Vector
getVector2 input = Vector2 x y
    where 
        x:y:_ = map (read::String->Float) (splitOn ", " input)

processInput :: (String -> Vector) -> [String] -> [Hailstone]
processInput _ [] = []
processInput getVector (x:xs) = (getVector pos, getVector dir):(processInput getVector xs)
    where 
        (pos:dir:_) = splitOn " @ " x
  
getPoint :: Hailstone -> Float -> Vector
getPoint ((Vector2 pos1X pos1Y), (Vector2 dir1X dir1Y)) scale = Vector2 (pos1X + scale * dir1X) (pos1Y + scale * dir1Y)

pointInBox :: Vector -> Vector -> Bool
pointInBox (Vector2 posX posY) (Vector2 min max) = (posX >= min) && (posX <= max) && (posY >= min) && (posY <= max)

didTheyCross :: Hailstone -> Hailstone -> Vector -> Bool
didTheyCross hailstone1 hailstone2 boundary
    | length (filter (< 0) intersectionTime) > 0 = False
    | length (filter isInfinite intersectionTime) > 0 = False
    | otherwise = pointInBox intersectionPoint boundary
    where
        intersectionTime = solveMatrix $ getMatrix hailstone1 hailstone2
        intersectionPoint = getPoint hailstone1 (intersectionTime!!0)

getMatrix :: Hailstone -> Hailstone -> Matrix
getMatrix ((Vector2 pos1X pos1Y), (Vector2 dir1X dir1Y)) ((Vector2 pos2X pos2Y), (Vector2 dir2X dir2Y)) = [eqX, eqY]
    where
        eqX = [dir1X, (-dir2X), pos2X - pos1X]
        eqY = [dir1Y, (-dir2Y), pos2Y - pos1Y]

solveMatrix :: Matrix -> Row
solveMatrix [] = []
solveMatrix matrix = foldr next [last (last reducedMatrix)] (init reducedMatrix)
    where
        reducedMatrix = foldl reducePivot matrix [0 .. length matrix - 1]
        next :: Row -> Row -> Row
        next row found = solution:found
            where
                subpart = init $ drop (length matrix - length found) row
                solution = last row - sum (zipWith (*) found subpart)

reducePivot :: Matrix -> Int -> Matrix
reducePivot matrix pivotNum = take pivotNum matrix ++ [newRow] ++ nextRows
    where
        row = matrix!!pivotNum
        newRow = map (\x -> x / (row!!pivotNum)) row
        reduceRow :: Row -> Row
        reduceRow rRow = zipWith (\a b -> k * a - b) newRow rRow
            where
                k = rRow!!pivotNum
        nextRows = map reduceRow $ drop (pivotNum + 1) matrix

getAllPermutations :: [Hailstone] -> [(Hailstone, Hailstone)]
getAllPermutations [x] = []
getAllPermutations (x:xs) = (zip (replicate (length xs) x) xs) ++ (getAllPermutations xs)

solve1 :: [String] -> Int
solve1 input = length $ filter (== True) $ map (\(x, y) -> didTheyCross x y (Vector2 200000000000000 400000000000000) ) $ getAllPermutations hailstones
    where
        hailstones = processInput getVector2 input

main = do
    rawInput <- readFile "day24.txt"
    let input = (splitOn "\r\n" rawInput)
    print $ solve1 input
