import Data.List.Split
import Data.List
import Data.Char
import qualified Data.Set as S
import qualified Data.Map as M
import Debug.Trace
import System.Random

type Node = S.Set String
type Graph = M.Map Node [Node] 
type Edge = (Node, Node)

getNodeFromString :: String -> [(Node, [Node])]
getNodeFromString input = getNodes $ splitOn " " childNodes
    where
        rootNode:childNodes:_ = splitOn ": " input
        getNodes [] = []
        getNodes (child:next) = [(S.fromList [rootNode], [S.fromList [child]]), (S.fromList [child], [S.fromList [rootNode]])] ++ getNodes next

createGraph :: [String] -> Graph
createGraph input = foldl (\x y -> M.unionWith (++) x (M.fromList [y])) M.empty nodeList
    where
        nodeList = concat $ map getNodeFromString input

severPath :: Graph -> Edge -> Graph
severPath graph (node1, node2) = graphWithoutPath
    where
        node1Children = filter (/= node2) $ graph M.! node1
        node2Children = filter (/= node1) $ graph M.! node2
        graphWithoutPath = M.union (M.fromList [(node1, node1Children), (node2, node2Children)]) graph

getEdges :: [String] -> [Edge]
getEdges [] = []
getEdges (input:rest) = (zip (replicate (length childNodes) (S.fromList [rootNode])) (map (\x -> S.fromList [x]) childNodes)) ++ getEdges rest
    where
        rootNode:rawChildNodes:_ = splitOn ": " input
        childNodes = splitOn " " rawChildNodes

updateNodes :: Graph -> [Node] -> Node -> Node -> Graph
updateNodes graph [] _ _ = graph
updateNodes graph (currNode:rest) oldNode newNode = updateNodes newGraph rest oldNode newNode
    where
        currChildren = graph M.! currNode
        newChildren = filter (/= oldNode) currChildren ++ [newNode]
        newGraph = M.union (M.fromList [(currNode, newChildren)]) graph

updateEdges :: [Edge] -> Node -> Node -> [Edge]
updateEdges edges oldNode newNode = map (\(x, y) -> (if x == oldNode then newNode else x, if y == oldNode then newNode else y)) edges

removeSelfEdges :: [Edge] -> [Edge]
removeSelfEdges [] = []
removeSelfEdges ((node1, node2):rest) = if node1 == node2 then removeSelfEdges rest else (node1, node2):(removeSelfEdges rest)

collapseEdge :: Graph -> Edge -> Graph
collapseEdge graph (node1, node2) = newGraph
    where
        combinedRootNode = S.union node1 node2
        node1Children = filter (/= node2) (graph M.! node1)
        node2Children = filter (/= node1) (graph M.! node2) 
        updatedGraph = updateNodes graph node1Children node1 combinedRootNode
        updatedGraph' = updateNodes updatedGraph node2Children node2 combinedRootNode
        updatedGraph'' = M.delete node1 updatedGraph'
        updatedGraph''' = M.delete node2 updatedGraph''
        newGraph = M.union (M.fromList [(combinedRootNode, node1Children ++ node2Children)]) updatedGraph'''

getSplit :: Graph -> [Edge] -> (Graph, [Edge])
getSplit graph (currEdge@(node1, node2):rest) 
    | length graph == 2 = (graph, currEdge:rest)
    | otherwise = getSplit newGraph newEdges
        where
            combinedRootNode = S.union node1 node2
            newGraph = collapseEdge graph currEdge
            edge1 = updateEdges rest node1 combinedRootNode
            edge2 = updateEdges edge1 node2 combinedRootNode
            newEdges = removeSelfEdges edge2

shuffleList :: (RandomGen g) => g -> [a] -> [a] -> ([a], g)
shuffleList g  [] acc = (acc, g)
shuffleList g edges acc = shuffleList newG newEdges newAcc
    where
        (nextIndex, newG) = getRn 0 (length edges - 1) g
        newAcc = acc ++ [edges!!nextIndex]
        newEdges = let (h, t) = splitAt nextIndex edges in h ++ (drop 1 t)

getRn :: (RandomGen g) => Int -> Int -> g -> (Int, g)
getRn lo hi g = randomR (lo, hi) g

getSplit3 :: (RandomGen g) => g -> Graph -> [Edge] -> (Graph, [Edge])
getSplit3 g graph edges
    | length newEdges == 3 = (newGraph, newEdges)
    | otherwise = trace ("Hi") getSplit3 newG graph shuffledEdges
    where
        (shuffledEdges, newG) = shuffleList g edges []
        (newGraph, newEdges) = getSplit graph shuffledEdges

main = do
    rawInput <- readFile "day25.txt"
    let input = (splitOn "\r\n" rawInput)
    let graph = createGraph input
    let edges = getEdges input
    let init = mkStdGen 1125123412123123
    let (sG, sE) = getSplit3 init graph edges
    print $ sG
    print $ sE
    print $ map (\x -> length x) (M.keys sG)