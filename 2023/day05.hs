import Data.List.Split
import Data.List
import Data.Char
import Data.Function

type AlmanacEntry = (Int, Int, Int)
type Almanac = [AlmanacEntry]

parseSeeds :: String -> [Int]
parseSeeds seeds = (map (read::String->Int)) parsedSeeds
    where 
        parsedSeeds = splitOn " " $ head $ (drop 1 $ splitOn ": " seeds)

parseAlmanacEntry :: String -> AlmanacEntry
parseAlmanacEntry almanacEntry = (source, destination, length)
    where 
        destination:source:length:_ = (map (read::String->Int)) $ splitOn " " almanacEntry

buildAlmanac :: String -> Almanac
buildAlmanac rawAlmanac = sort (parseAlmanacEntry <$> parsedAlmanacBlock)
    where
        parsedAlmanacBlock = drop 1 $ (splitOn "\r\n" rawAlmanac)

expandAlmanac :: Almanac -> Int -> Almanac -> Almanac
expandAlmanac [] currIndex acc = acc
expandAlmanac (almanacEntry@(source, destination, length):xs) currIndex acc
    | currIndex < source = expandAlmanac xs (source + length) (acc ++ [(currIndex, currIndex, source - currIndex)] ++ [almanacEntry])
    | otherwise = expandAlmanac xs (source + length) (acc ++ [almanacEntry])

findDestination :: Almanac -> Int -> Int
findDestination [] target = target
findDestination (x@(source, destination, length):xs) target 
    | target < source = target
    | target < (source + length) = target - source + destination
    | otherwise = findDestination xs target

findLocation :: [Almanac] -> Int -> Int
findLocation [] target = target
findLocation (x:xs) target = findLocation xs (findDestination x target)

solve1 :: [String] -> Int
solve1 (rawSeeds:rest) = minimum locations
    where
        seedList = parseSeeds rawSeeds
        parsedAlmanacList = buildAlmanac <$> rest
        almanacList = map (\x -> expandAlmanac x 0 []) parsedAlmanacList
        locations = findLocation almanacList <$> seedList

--- Part 2 ----

type SeedRange = (Int, Int)

mergeInterval :: [SeedRange] -> [SeedRange]
mergeInterval [] = []
mergeInterval (x:[]) = [x]
mergeInterval ((s1, e1):(s2, e2):rest)
    | e1 < s2 = (s1, e1):mergeInterval ((s2, e2):rest)
    | e1 >= s2 && e1 < e2 = mergeInterval ((s1, e2):rest)
    | e1 >= e2 = mergeInterval ((s1, e1):rest)

generateSeedList :: [Int] -> [SeedRange] -> [SeedRange]
generateSeedList [] acc = acc
generateSeedList (source:length:rest) acc = generateSeedList rest (acc ++ [(source, source + length - 1)])

expandSeedList :: [SeedRange] -> [Int]
expandSeedList seedListIntervals = concat $ map (\(s, e) -> [s .. e]) seedListIntervals

findLocations :: [Almanac] -> [SeedRange] -> [SeedRange] -> [SeedRange]
findLocations (almanac:rest) [] acc = findLocations rest (mergeInterval $ sort acc) []
findLocations ([]:rest) seedRanges acc = findLocations rest (mergeInterval $ sort (acc ++ seedRanges)) []
findLocations [] seedRanges acc = seedRanges
findLocations almanac@((almanacEntry@(source, destination, length):aeRest):aRest) (seedRange@(start, end):srRest) acc 
    | start < endLimit && end < endLimit = findLocations almanac srRest (acc ++ [(findDestinationV2 almanacEntry start, findDestinationV2 almanacEntry end)])
    | start < endLimit && end >= endLimit = findLocations (aeRest:aRest) ((endLimit, end):srRest) (acc ++ [(findDestinationV2 almanacEntry start, findDestinationV2 almanacEntry (endLimit - 1))])
    | otherwise = findLocations (aeRest:aRest) (seedRange:srRest) acc
        where
            endLimit = source + length
            findDestinationV2 (start, destination, length) target = target - source + destination

solve2 :: [String] -> Int
solve2 (rawSeeds:rest) = fst $ head $ sort locations
    where
        seedList = mergeInterval (sort $ generateSeedList (parseSeeds rawSeeds) [])
        parsedAlmanacList = buildAlmanac <$> rest
        almanacList = map (\x -> expandAlmanac x 0 []) parsedAlmanacList
        locations = findLocations almanacList seedList []

main = do
    rawInput <- readFile "day05.txt"
    let input = (splitOn "\r\n\r\n" rawInput)
    print $ solve1 input
    print $ solve2 input

