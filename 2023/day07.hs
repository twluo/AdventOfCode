import Data.List.Split
import Data.List
import Data.Char
import Data.Function

--- Part 1 ---

type Hand = (String, Int, Int)

getHands :: [String] -> [Hand]
getHands [] = []
getHands (x:xs) = (cards, rank, points):(getHands xs)
    where
        (cards:rawPoints:_) = splitOn " " x
        points = (read::String->Int) rawPoints
        rank = getRank cards

getRank :: String -> Int
getRank hand 
    | length groupHand == 1 = 7 -- 5 of a kid
    | length groupHand == 2 && length (head groupHand) == 4 = 6 -- Four of a kind
    | length groupHand == 2 && length (head groupHand) == 3 = 5 -- Full House
    | length groupHand == 3 && length (head groupHand) == 3 = 4 -- Three of a kind
    | length groupHand == 3 && length (head groupHand) == 2 = 3 -- Two Pairs
    | length groupHand == 4 = 2                                 -- One Pair
    | otherwise = 1                                             -- High Card
    where
        groupHand = sortBy (\x y -> compare (length y) (length x)) (group $ sort hand)
        
getCardValue :: Char -> Int
getCardValue x
    | isDigit x = digitToInt x
    | x == 'T' = 10
    | x == 'J' = 11
    | x == 'Q' = 12
    | x == 'K' = 13
    | x == 'A' = 14

compareHands :: Hand -> Hand -> Ordering
compareHands (cards1, rank1, _) (cards2, rank2, _)
    | rank1 < rank2 = GT
    | rank2 > rank1 = LT
    | rank1 == rank2 = compareCards cards1 cards2
    | otherwise = EQ
    
compareCards :: String -> String -> Ordering
compareCards "" "" = EQ
compareCards (x:xs) (y:ys)
    | getCardValue x < getCardValue y = GT
    | getCardValue x > getCardValue y = LT
    | getCardValue x == getCardValue y = compareCards xs ys

solve1 :: [String] -> Int
solve1 input = sum scoreList
    where
        handList = reverse $ sortBy compareHands (getHands input)
        scoreList = map (\((_, _, score), rank) -> rank * score) (zip handList ([1 .. (length handList)]))

---- Part 2 ----

getHandsWithJoker :: [String] -> [Hand]
getHandsWithJoker [] = []
getHandsWithJoker (x:xs) = (cards, rank, points):(getHandsWithJoker xs)
    where
        (cards:rawPoints:_) = splitOn " " x
        points = (read::String->Int) rawPoints
        rank = getRankWithJoker cards

-- Add the number of jokers to the group with the highest number of cards
getRankWithJoker :: String -> Int
getRankWithJoker hand
    | numberOfJokers == 0 = getRank hand                                         -- no jokers 
    | numberOfJokers == 5 = 7                                                    -- 5 of a kind of jokers
    | length groupHand == 1 = 7                                                  -- 5 of a kind
    | length groupHand == 2 && length (head groupHand) + numberOfJokers == 4 = 6 -- Four of a kind
    | length groupHand == 2 && length (head groupHand) + numberOfJokers == 3 = 5 -- Full House
    | length groupHand == 3 && length (head groupHand) + numberOfJokers == 3 = 4 -- Three of a kind
    | length groupHand == 3 && length (head groupHand) + numberOfJokers == 2 = 3 -- Two Pairs
    | length groupHand == 4 = 2                                                  -- One Pair
    | otherwise = 1                                                              -- High Card
    where 
        handWithoutJoker = filter (\x -> x /= 'J') hand
        numberOfJokers = 5 - length handWithoutJoker
        groupHand = sortBy (\x y -> compare (length y) (length x)) (group $ sort handWithoutJoker)

getCardValueV2 :: Char -> Int
getCardValueV2 x
    | isDigit x = digitToInt x
    | x == 'T' = 10
    | x == 'J' = 1
    | x == 'Q' = 12
    | x == 'K' = 13
    | x == 'A' = 14

compareHandsV2 :: Hand -> Hand -> Ordering
compareHandsV2 (cards1, rank1, _) (cards2, rank2, _)
    | rank1 < rank2 = GT
    | rank2 > rank1 = LT
    | rank1 == rank2 = compareCardsV2 cards1 cards2
    | otherwise = EQ
    
compareCardsV2 :: String -> String -> Ordering
compareCardsV2 "" "" = EQ
compareCardsV2 (x:xs) (y:ys)
    | getCardValueV2 x < getCardValueV2 y = GT
    | getCardValueV2 x > getCardValueV2 y = LT
    | getCardValueV2 x == getCardValueV2 y = compareCardsV2 xs ys

solve2 :: [String] -> Int
solve2 input = sum scoreList
    where
        handList = reverse $ sortBy compareHandsV2 (getHandsWithJoker input)
        scoreList = map (\((_, _, score), rank) -> rank * score) (zip handList ([1 .. (length handList)]))

main = do
    rawInput <- readFile "day07.txt"
    let input = (splitOn "\r\n" rawInput)
    print $ solve1 input
    print $ solve2 input