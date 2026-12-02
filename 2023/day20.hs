import Data.List.Split
import Data.List
import Data.Char
import qualified Data.Map as M

type Target = String
type State = Bool
type Memory = M.Map Target State
type Modules = M.Map Target Module
type Cache = M.Map Modules (Modules, Int, Int)

data Module = 
      Broadcaster [Target]
    | FlipFlop    [Target] State
    | Conjunction [Target] Memory
    | Output
    deriving (Show, Eq, Ord)

data Signal = Value Bool Target | Blank deriving (Show, Eq)

processInputs :: [String] -> Modules
processInputs inputs = updatedModules
    where
        moduleList = processInput <$> inputs
        modules = M.fromList moduleList
        updatedModules = updateConjunctions modules moduleList

processInput :: String -> (Target, Module)
processInput ('%':rest) = (name, FlipFlop targets False)
    where   
        name:rawTargets:_ = splitOn " -> " rest
        targets = splitOn ", " rawTargets
processInput ('&':rest) = (name, Conjunction targets M.empty)
    where
        name:rawTargets:_ = splitOn " -> " rest
        targets = splitOn ", " rawTargets
processInput rest = ("broadcaster", Broadcaster (splitOn ", " $ (splitOn " -> " rest)!!1))

updateConjunctions :: Modules -> [(Target, Module)] -> Modules
updateConjunctions modules [] = modules
updateConjunctions modules ((name, x):rest) =
    case x of 
        Conjunction targets memory -> updateConjunctions modules rest
        otherwise -> updateConjunctions (updateConjunction modules name (getTargets x)) rest
        
updateConjunction :: Modules -> Target -> [Target] -> Modules
updateConjunction modules _ [] = modules
updateConjunction modules source (x:rest) = 
    case M.lookup x modules of 
        Just (Conjunction targets memory) -> updateConjunction (M.insert x (Conjunction targets (M.insert source False memory)) modules) source rest
        otherwise -> updateConjunction modules source rest

getTargets :: Module -> [Target]
getTargets x = 
    case x of
        Broadcaster targets -> targets
        FlipFlop targets state -> targets
        Conjunction targets memory -> targets
        Output -> []

getModule :: Modules -> Target -> Module
getModule modules target =
    case M.lookup target modules of
        Just x -> x
        Nothing -> Output

evaluateModule :: Target -> Module -> Signal -> (Module, Signal)
evaluateModule name x@(Output) (Value power source) = (x, Blank)
evaluateModule name x@(Broadcaster targets) (Value power source) = (x, Value power name)
evaluateModule name x@(FlipFlop targets state) (Value power source) = if (not power) then (FlipFlop targets (not state), Value (not state) name) else (x, Blank)
evaluateModule name (Conjunction targets memory) (Value power source) = (Conjunction targets newMemory, Value conjunctionOutput name)
    where
        newMemory = M.insert source power memory
        conjunctionOutput = not $ all (== True) (M.elems newMemory)
{--
pressButton :: Modules -> [(Target, Signal)] -> Int -> Int -> [(Target, Signal)] -> (Modules, Int, Int, [(Target, Signal)])
pressButton modules [] highAcc lowAcc debugAcc = (modules, highAcc, lowAcc, debugAcc)
pressButton modules ((target, signal):rest) highAcc lowAcc debugAcc = pressButton newModules (rest ++ nextTargets) newHighAcc newLowAcc (debugAcc ++ [(target, signal)])
    where
        x = getModule modules target
        targets = getTargets x
        (newModule, newSignal) = evaluateModule target x signal 
        nextTargets = if newSignal == Blank then [] else zip targets (replicate (length targets) newSignal)
        (newHighAcc, newLowAcc) = 
            case signal of
                Blank -> (highAcc, lowAcc)
                Value True  name -> (highAcc + 1, lowAcc)
                Value False name -> (highAcc, lowAcc + 1)
        newModules = M.insert target newModule modules
--}
pressButton :: Modules -> [(Target, Signal)] -> Int -> Int -> (Modules, Int, Int)
pressButton modules [] highAcc lowAcc = (modules, highAcc, lowAcc)
pressButton modules ((target, signal):rest) highAcc lowAcc = pressButton newModules (rest ++ nextTargets) newHighAcc newLowAcc
    where
        x = getModule modules target
        targets = getTargets x
        (newModule, newSignal) = evaluateModule target x signal 
        nextTargets = if newSignal == Blank then [] else zip targets (replicate (length targets) newSignal)
        (newHighAcc, newLowAcc) = 
            case signal of
                Blank -> (highAcc, lowAcc)
                Value True  name -> (highAcc + 1, lowAcc)
                Value False name -> (highAcc, lowAcc + 1)
        newModules = M.insert target newModule modules

pressButtonXTimes :: Cache -> Modules -> Int -> Int -> Int -> (Int, Int)
pressButtonXTimes _ _ 0 highAcc lowAcc = (highAcc, lowAcc)
pressButtonXTimes cache input x (-1) (-1) = (x, x)
pressButtonXTimes cache input x highAcc lowAcc = pressButtonXTimes newCache newInput (x - 1) newHighAcc newLowAcc
    where
        (newInput, highAccAdd, lowAccAdd) =
            case M.lookup input cache of
                Just x -> x
                Nothing -> pressButton input [("broadcaster", Value False "Button")] 0 0
        newCache = M.insert input (newInput, highAccAdd, lowAccAdd) cache
        newHighAcc = highAcc + highAccAdd
        newLowAcc = lowAcc + lowAccAdd

solve1 :: [String] -> Int
solve1 input = high * low 
    where
        initialModule = processInputs input
        (high, low) = pressButtonXTimes M.empty initialModule 1000 0 0
--- Part 2 ---

type CacheV2 = M.Map Modules (Modules, Bool)

pressButtonV2 :: Modules -> [(Target, Signal)] -> (Modules, Bool)
pressButtonV2 modules [] = (modules, False)
pressButtonV2 modules (("rx", Value False name):rest) = (modules, True)
pressButtonV2 modules ((target, signal):rest) = pressButtonV2 newModules (rest ++ nextTargets)
    where
        x = getModule modules target
        targets = getTargets x
        (newModule, newSignal) = evaluateModule target x signal 
        nextTargets = if newSignal == Blank then [] else zip targets (replicate (length targets) newSignal)
        newModules = M.insert target newModule modules     

findLowRx :: CacheV2 -> Modules -> Int -> Int
findLowRx cache input x = if check then x else findLowRx newCache newInput (x + 1)
    where
        (newInput, check) = 
            case M.lookup input cache of
                Just x -> x
                Nothing -> pressButtonV2 input [("broadcaster", Value False "Button")]
        newCache = M.insert input (newInput, check) cache

main = do
    rawInput <- readFile "day20.txt"
    let input = (splitOn "\r\n" rawInput)
    print $ solve1 input
    print $ findLowRx M.empty (processInputs input) 1