import Data.List.Split
import Data.List
import Data.Char
import qualified Data.Map as M
import qualified Data.Set as S
import Debug.Trace

type Coord = (Int, Int, Int)
type Id = Int
type Graph = M.Map Coord Id
type Block = (Id, (Coord, Coord))
type Blocks = [Block]
type SupportList = (Id, [Id])

getBlocks :: Coord -> Coord -> [Coord]
getBlocks (x1, y1, z1) (x2, y2, z2) = [(x, y, z) | x <- [x1..x2], y <- [y1..y2], z <- [z1..z2]]

processInput :: (String, Id) -> ([(Coord, Id)], Block)
processInput (input, id) = (zip coords (replicate (length coords) id), (id,((x1,y1,z1), (x2,y2,z2))))
    where
        firstBlock:lastBlock:_ = splitOn "~" input
        x1:y1:z1:_ = (read::String->Int) <$> (splitOn "," firstBlock)
        x2:y2:z2:_ = (read::String->Int) <$> (splitOn "," lastBlock)
        coords = getBlocks (x1, y1, z1) (x2, y2, z2)

processInputs :: [String] -> (Graph, Blocks)
processInputs inputs = (M.fromList coordIdList, sortBy sortByZ idCoordList)
    where
        processedInput = processInput <$> zip inputs [0 .. (length inputs)]
        coordIdList = concat $ map fst processedInput
        idCoordList = map snd processedInput

getId :: Graph -> Coord -> Id
getId graph coord =
    case M.lookup coord graph of
        Just (id) -> id
        Nothing -> (-1)

sortByZ :: Block -> Block -> Ordering
sortByZ (_, ((_, _, z1), _)) (_, ((_, _, z2), _)) = compare z1 z2

findLowestPoint :: Graph -> Coord -> Int
findLowestPoint graph (x, y, z) = z - newZ
    where
        zList = map (\z' -> (getId graph (x, y, z'), z')) [1 .. (z - 1)]
        newZ = getLowestPoint $ reverse zList
        getLowestPoint [] = 1
        getLowestPoint ((i, j):rest) = if i /= -1 then (j + 1) else getLowestPoint rest

updateGraph :: Graph -> Block -> Int -> (Graph, Block)
updateGraph graph (id, ((x1, y1, z1), (x2, y2, z2))) newZ = (newGraph, (id, ((x1, y1, z1 - newZ), (x2, y2, z2 - newZ))))
        where
            oldBlockRange = getBlocks (x1, y1, z1) (x2, y2, z2)
            clearedBlocks = M.fromList $ zip oldBlockRange (replicate (length oldBlockRange) (-1))
            newBlockRange = getBlocks (x1, y1, z1 - newZ) (x2, y2, z2 - newZ)
            fallenBlocks = M.fromList $ zip newBlockRange (replicate (length newBlockRange) id)
            newGraph = M.union (M.union fallenBlocks clearedBlocks) graph

applyGravity :: Graph -> Block -> (Graph, Block)
applyGravity graph block@(id, ((x1, y1, z1), (x2, y2, z2)))
    | z1 /= z2 = updateGraph graph block (findLowestPoint graph (x1, y1, z1))
    | otherwise = updateGraph graph block lowestZ
        where
            blocks = getBlocks (x1, y1, z1) (x2, y2, z2)
            lowestPoints = map (\x -> findLowestPoint graph x) blocks
            lowestZ = minimum lowestPoints

applyGravityToAll :: Graph -> [Block] -> [Block] -> (Graph, [Block])
applyGravityToAll graph [] acc = (graph, acc)
applyGravityToAll graph (block:rest) acc = applyGravityToAll newGraph rest (acc ++ [newBlock])
    where
        (newGraph, newBlock) = applyGravity graph block

getSupportList :: Graph -> Block -> SupportList
getSupportList graph block@(id, ((x1, y1, z1), (x2, y2, z2))) 
    | z1 /= z2 = (id, filter (/= -1) [getId graph (x1, y1, (z1 - 1))])
    | otherwise = (id, supportList)
    where
        supportList = filter (/= -1) (map (\(x, y, z) -> getId graph (x, y, z - 1)) (getBlocks (x1, y1, z1) (x2, y2, z2)))

canRemove :: [SupportList] -> Id -> Bool
canRemove [] _ = True
canRemove ((currId, support):rest) id 
    | currId == id = canRemove rest id
    | support == [] = canRemove rest id
    | otherwise = if newSupport == [] then False else canRemove rest id
    where
        newSupport = filter (/= id) support

solve1 :: [String] -> Int
solve1 input = length $ filter (== True) $ map (\x -> canRemove supportList x) [0 .. (length supportList) - 1]
    where
        (graph, reverseGraph) = processInputs input
        (newGraph, blockList) = applyGravityToAll graph reverseGraph []
        supportList = map (\x -> getSupportList newGraph x) blockList

---- Part 2 -----

type Cache = M.Map Id (S.Set Id)
type DependencyGraph = M.Map Id [Id]

getReverseSupportList :: Graph -> Block -> SupportList
getReverseSupportList graph block@(id, ((x1, y1, z1), (x2, y2, z2))) 
    | z1 /= z2 = (id, filter (/= -1) [getId graph (x2, y2, (z2 + 1))])
    | otherwise = (id, supportList)
    where
        supportList = filter (/= -1) (map (\(x, y, z) -> getId graph (x, y, z + 1)) (getBlocks (x1, y1, z1) (x2, y2, z2)))

setUpCache :: Int -> DependencyGraph -> Cache
setUpCache max dependentGraph = cache
    where
        cache = M.fromList [(id, getDependentBlocks cache dependentGraph id) | id <- [0 .. max]]

getDependentBlocks :: Cache -> DependencyGraph -> Id -> (S.Set Id)
getDependentBlocks cache dependentGraph id = joinDependents (map (\x -> cache M.! x) dependents) (S.fromList dependents)
    where
        dependents = dependentGraph M.! id

joinDependents :: [S.Set Id] -> S.Set Id -> S.Set Id
joinDependents [] acc = acc
joinDependents (x:xs) acc = joinDependents xs (S.union acc x)

main = do
    rawInput <- readFile "day22.txt"
    let input = (splitOn "\r\n" rawInput)
    print $ solve1 input
    let (graph, reverseGraph) = processInputs input
    let (newGraph, blockList) = applyGravityToAll graph reverseGraph []
    let dependentList = map (\x -> getReverseSupportList newGraph x) blockList
    let supportList = map (\x -> getSupportList newGraph x) blockList
    print $ setUpCache ((length supportList) - 1) (M.fromList dependentList)
    print $ sum $ map (\(x, y) -> length y) $ filter (\(x, y) -> not $ canRemove supportList x) $ M.toList $ setUpCache ((length supportList) - 1) (M.fromList dependentList)