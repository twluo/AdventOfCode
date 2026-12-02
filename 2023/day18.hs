import Data.List.Split
import Data.List
import Data.Char

type Graph = [String]
type Instruction = (Char, Int)
type Coord = (Int, Int)
type Shape = Char
type Hole = (Coord, Shape)

processInput :: [String] -> [Instruction]
processInput [] = []
processInput (x:xs) = (dir, count):(processInput xs)
    where
        (dir:_):rawCount:_ = splitOn " " x
        count = (read::String->Int) rawCount

dig :: [Instruction] -> Coord -> [Hole]
dig [x] _ = []
dig (('R', count):rest) (x, y) = firstHoles ++ lastHole ++ dig rest (x + count, y)
    where
        firstHoles = [((x', y), '-') | x' <- [(x + 1) .. (x + count - 1)]]
        (nextDir, _) = head rest
        lastShape = if nextDir == 'D' then '7' else 'J'
        lastHole = [((x + count, y), lastShape)]
dig (('L', count):rest) (x, y) = firstHoles ++ lastHole ++ dig rest (x - count, y)
    where
        firstHoles = reverse [((x', y), '-') | x' <- [(x - count + 1) .. (x - 1)]]
        (nextDir, _) = head rest
        lastShape = if nextDir == 'D' then 'F' else 'L'
        lastHole = [((x - count, y), lastShape)]
dig (('U', count):rest) (x, y) = firstHoles ++ lastHole ++ dig rest (x, y - count)
    where
        firstHoles = reverse [((x, y'), '|') | y' <- [(y - count + 1) .. (y - 1)]]
        (nextDir, _) = head rest
        lastShape = if nextDir == 'L' then '7' else 'F'
        lastHole = [((x, y - count), lastShape)]
dig (('D', count):rest) (x, y) = firstHoles ++ lastHole ++ dig rest (x, y + count)
    where
        firstHoles = [((x, y'), '|') | y' <- [(y + 1) .. (y + count - 1)]]
        (nextDir, _) = head rest
        lastShape = if nextDir == 'L' then 'J' else 'L'
        lastHole = [((x, y + count), lastShape)]

getCorners :: [Hole] -> (Int, Int, Int, Int)
getCorners boundaries = (minX, minY, maxX, maxY)
    where
        xList = map (\((x, _), _) -> x) boundaries
        yList = map (\((_, y), _) -> y) boundaries
        minX = minimum xList
        minY = minimum yList
        maxX = (maximum xList) - minX
        maxY = (maximum yList) - minY

centerHoles :: [Hole] -> (Int, Int) -> [Hole]
centerHoles holes (minX, minY) = map (\((x, y), s) -> ((x - minX, y - minY), s)) holes

drawPath :: [[Coord]] -> [Hole] -> String -> Graph
drawPath [] _ _ = []
drawPath ([]:bigNext) path acc = acc:(drawPath bigNext path "")
drawPath ((coord:next):bigNext) path acc
    | (length $ shape) == 1 = drawPath (next:bigNext) path (acc ++ [snd (head shape)])
    | otherwise = drawPath (next:bigNext) path (acc ++ "#")
    where
        shape = filter (\(x, _) -> x == coord) path

getCoordList :: (Int, Int) -> [[Coord]]
getCoordList (maxX, maxY) = map (\y -> map (\x -> (x, y)) [0..maxX]) [0..maxY]


renderFilledMap :: Graph -> [[Coord]] -> Shape -> Bool -> String -> [String] -> [String]
renderFilledMap graph [] _ _ _ yAcc = yAcc
renderFilledMap graph ([]:rest) _ _ xAcc yAcc = renderFilledMap graph rest '.' False "" (yAcc ++ [xAcc])
renderFilledMap graph ((currCoord@(x, y):xRest):yRest) lastShape penStatus xAcc yAcc
    | (currShape == '|') = renderFilledMap graph (xRest:yRest) lastShape (not penStatus) (xAcc ++ [currShape]) yAcc
    | (currShape == '-') = renderFilledMap graph (xRest:yRest) lastShape penStatus (xAcc ++ [currShape]) yAcc
    | (currShape == '7') && (lastShape == 'L') = renderFilledMap graph (xRest:yRest) lastShape (not penStatus) (xAcc ++ [currShape]) yAcc
    | (currShape == 'J') && (lastShape == 'F') = renderFilledMap graph (xRest:yRest) lastShape (not penStatus) (xAcc ++ [currShape]) yAcc
    | (currShape /= '#') = renderFilledMap graph (xRest:yRest) currShape penStatus (xAcc ++ [currShape]) yAcc
    | penStatus = renderFilledMap graph (xRest:yRest) lastShape penStatus (xAcc ++ "1") yAcc
    | otherwise = renderFilledMap graph (xRest:yRest) lastShape penStatus (xAcc ++ "0") yAcc
        where
            currShape = graph!!y!!x

solve1 :: [String] -> Int
solve1 input = length $ filter (/= '0') $ concat filledHole
    where
        instructions = processInput input
        bounds = dig (instructions ++ [head instructions]) (0, 0)
        (minX, minY, maxX, maxY) = getCorners bounds
        centeredBounds = centerHoles bounds (minX, minY)
        coordList = getCoordList (maxX, maxY)
        path = drawPath coordList centeredBounds ""
        filledHole = renderFilledMap path coordList '.' False "" []

countInside :: [Instruction] -> Int -> Bool -> Int
countInside [] _ _ = 0
countInside (('R', count):(rest@(('D', _):_))) currCount False = currCount                         + countInside rest (currCount + count - 1) True
countInside (('R', count):(rest@(('D', _):_))) currCount True  = currCount                 + countInside rest (currCount + count)     True
countInside (('L', count):(rest@(('D', _):_))) currCount True  = (currCount - count)       + countInside rest (currCount - count)     True
countInside (('D', count):rest)                currCount True  = (currCount * (count - 1)) + countInside rest (currCount)             True
countInside (('L', count):(rest@(('U', _):_))) currCount True  = currCount                         + countInside rest (currCount - count - 1) False
countInside (('L', count):(rest@(('U', _):_))) currCount False = currCount                 + countInside rest (currCount + count)     False
countInside (('R', count):(rest@(('U', _):_))) currCount False = (currCount - count)       + countInside rest (currCount - count)     False
countInside (('U', count):rest)                currCount False = (currCount * (count - 1)) + countInside rest (currCount)             False
--countInside (('L', count):(rest@(('D', _):_))) currCount False = 0                         + countInside rest (currCount + count - 1) True
countInside (('R', count):(rest@(('U', _):_))) currCount True  = currCount                 + countInside rest (currCount + count - 1) True
countInside (('U', count):rest) currCount True = 0 + countInside rest currCount True
countInside (x:xs) _ shouldWrite = error $ show (x, shouldWrite, head xs)

findStart :: [Instruction] -> [Instruction] -> [Instruction]
findStart _ (x:y:z:[]) = []
findStart oldInstruction newInstructions
    | (firstDir == 'U') && (secondDir == 'R') && (thirdDir == 'D') = (drop 1 newInstructions) ++ (oldInstruction ++ [head newInstructions])
    | otherwise = findStart (oldInstruction ++ [head newInstructions]) (drop 1 newInstructions)
    where
        (firstDir, _) = newInstructions!!0
        (secondDir, _) = newInstructions!!1
        (thirdDir, _) = newInstructions!!2

main = do
    rawInput <- readFile "day18.txt"
    let input = (splitOn "\r\n" rawInput)
    print $ splitOn " " $ head input
    let parsedInput = processInput input
    let newInstructions = findStart [] (([head $ reverse parsedInput]) ++ (reverse $ drop 1 $ reverse parsedInput))
    print $ take 3 newInstructions
    print $ last newInstructions
    print $ solve1 input
    print $ take 2 $ processInput input
    print $ countInside parsedInput 0 False
    print $ countInside newInstructions 0 False
    --let boundary = drawPath (getCoordList (6, 9)) path ""
    --mapM print $ renderFilledMap boundary (getCoordList (6, 9)) '.' False "" []