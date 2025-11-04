module CourseworkOne where

import Halatro.Constants
import Halatro.Types

import Data.List (maximumBy, subsequences, sortBy, groupBy)
import Data.Ord (comparing)
--------------------------------------------------------------------------------
-- Part 1: check whether a played hand is a certain hand type

contains :: Hand -> HandType -> Bool
contains hand handType
    | isRoyalFlush hand && handType == RoyalFlush       = True
    | isStraightFlush hand && handType == StraightFlush = True
    | isFourOfAKind hand && handType == FourOfAKind     = True
    | isFullHouse hand && handType == FullHouse         = True
    | isFlush hand && handType == Flush                 = True
    | isStraight hand && handType == Straight           = True
    | isThreeOfAKind hand && handType == ThreeOfAKind   = True
    | isTwoPair hand && handType == TwoPair             = True
    | isPair hand && handType == Pair                   = True
    | isHighCard hand && handType == HighCard           = True
    | null hand && handType == None                     = True
    | otherwise                                         = False

------- HELPER FUNCTIONS -------

-- | Give every ranking a numerical value from 2 to 14
numRank :: Rank -> Int
numRank rank = fromEnum rank + 2

-- Given a card, this function gets its numerical value (2 to 14)
value :: Card -> Int
value (Card r _) = numRank r

-- Orders the cards from LOWER TO HIGHER rank
orderCardsLowHigh :: Hand -> [Card]
orderCardsLowHigh = sortBy (comparing rank)

-- Orders the cards from HIGHER TO LOWER rank
orderCardsHighLow :: Hand -> [Card]
orderCardsHighLow = reverse . sortBy (comparing rank)

-- Orders the cards from higher to lower rank and maps to type Rank
orderHandRanks :: Hand -> [Rank]
orderHandRanks = map rank . orderCardsLowHigh

-- Given a number, this function checks if there is a rank with that number of repetitions
cardsRepeated :: Int -> Hand -> Bool
cardsRepeated num hand = any ((>= num) . length) (sameRank hand)

-- Groups cards of the same suit
sameSuit :: Hand -> [[Card]]
sameSuit = groupBy (\c1 c2 -> suit c1 == suit c2) . sameSuitCards
           where sameSuitCards = sortBy (comparing suit)

-- Gives the sum of the numerical values of the cards in the hand
sumRanks :: Hand -> Int
sumRanks = sum . map value

-- x + (x+1) + (x+2) + (x+3) + (x+4) = 5x + 10. Generalisation of the sum of 5 consecutive ranks (taking the lowest card)
sumRanks' :: Hand -> Int
sumRanks' hand = 5 * value (head $ orderCardsLowHigh hand) + 10

-- Checks if a given list of 5 ranks is consecutive
isConsecutive :: [Rank] -> Bool
isConsecutive (x:y:ys) = y == succ x && isConsecutive (y:ys)
isConsecutive _ = True  -- Base case: empty list

-- Groups Cards that have the same Rank (i.e [Card Two Spades, Card Two Clubs, Card Ace Hearts] -> [[Card Two Spades, Card Two Clubs] , [Card Ace Hearts]])
sameRank :: Hand -> [[Card]]
sameRank = groupBy (\c1 c2 -> rank c1 == rank c2) . sameRankCards
           where sameRankCards = sortBy (comparing rank)

-- Check if a Move is a Discard
isDiscard :: Move -> Bool
isDiscard (Move Discard _) = True
isDiscard _ = False

------- HAND TYPE CHECKERS -------

isRoyalFlush :: Hand -> Bool
isRoyalFlush [] = False
isRoyalFlush hand = isStraightFlush hand && (orderHandRanks hand == [Ten, Jack, Queen, King, Ace]) -- The hand has to be a Straight Flush and have the order [Ace, King, Queen, Jack, Ten]

isStraightFlush :: Hand -> Bool
isStraightFlush [] = False
isStraightFlush hand = isStraight hand && isFlush hand 

isFourOfAKind :: Hand -> Bool
isFourOfAKind [] = False
isFourOfAKind hand = cardsRepeated 4 hand

isFullHouse :: Hand -> Bool
isFullHouse [] = False
isFullHouse hand = three && pair
                   where
                    sameRankRepetitions = map length (sameRank hand)
                    three = length (filter (== 3) sameRankRepetitions) == 1 -- Check there is a group with 3 repeated ranks
                    pair = length (filter (== 2) sameRankRepetitions) == 1 -- Check there is a group with 2 repeated ranks

isFlush :: Hand -> Bool
isFlush [] = False
isFlush hand = any ((== 5) . length) (sameSuit hand) -- 5 cards of the same suit

isStraight :: Hand -> Bool
isStraight [] = False
isStraight hand
 | orderHandRanks hand == [Two, Three, Four, Five, Ace]     = True
 | length hand == 5 && valueSumEq && consecutive            = True -- A straight has 5 consecutive cards and the sum of the values follow an equation (valueSumEq)
                                  -- ^
                                  -- Note: It would be sufficient for a straight to be 5 consecutive cards, but for some reason tests fail. It also fails if consecutive is not the last argument in the logic expression (i.e. consecutive && length hand == 5 && valueSumEq = True)
 | otherwise                                                = False
 where 
    valueSumEq = sumRanks hand == sumRanks' hand 
    consecutive = isConsecutive (orderHandRanks hand)
    

isThreeOfAKind :: Hand -> Bool
isThreeOfAKind [] = False
isThreeOfAKind hand = cardsRepeated 3 hand

isTwoPair :: Hand -> Bool
isTwoPair [] = False
isTwoPair hand = length (filter (>= 2) sameRankRepetitions) == 2 -- Check there are two groups having more than 2 repetitions in ranks
                 where sameRankRepetitions = map length (sameRank hand) -- Map the repeated ranks to the number of repetitions they have

isPair :: Hand -> Bool
isPair [] = False
isPair hand = cardsRepeated 2 hand

isHighCard :: Hand -> Bool
isHighCard [] = False
isHighCard hand = all ((== 1) . length) (sameRank hand) -- All cards have different ranks

--------------------------------------------------------------------------------
-- Part 2: identify the highest value hand type in a played hand

bestHandType :: Hand -> HandType
bestHandType hand
    | isRoyalFlush hand     = RoyalFlush
    | isStraightFlush hand  = StraightFlush
    | isFourOfAKind hand    = FourOfAKind
    | isFullHouse hand      = FullHouse
    | isFlush hand          = Flush
    | isStraight hand       = Straight
    | isThreeOfAKind hand   = ThreeOfAKind
    | isTwoPair hand        = TwoPair
    | isPair hand           = Pair
    | isHighCard hand       = HighCard
--  | []                    = None 

--------------------------------------------------------------------------------
-- Part 3: score a played hand

whichCardsScore :: Hand -> [Card]
whichCardsScore hand
    | isRoyalFlush hand     = hand
    | isStraightFlush hand  = hand
    | isFourOfAKind hand    = cardsRepeatedTimes 4
    | isFullHouse hand      = hand
    | isFlush hand          = hand
    | isStraight hand       = hand
    | isThreeOfAKind hand   = cardsRepeatedTimes 3
    | isTwoPair hand        = cardsRepeatedTimes 2
    | isPair hand           = cardsRepeatedTimes 2
    | isHighCard hand       = [head $ orderCardsHighLow hand] -- Take card with highest value
    | null hand             = []
    where cardsRepeatedTimes num = concat (filter ((== num) . length) (sameRank $ orderCardsHighLow hand)) -- Only takes the cards that are repeate i.e. [Ace, Ace, Four, Four, Two] -> [Ace, Ace, Four, Four]

-- Calculates the score of a hand
scoreHand :: Hand -> Int
scoreHand hand
    | null hand = 0
    | otherwise = (chips + cardValues) * multiplier
                    where
                    chips = fst (handTypeValues $ bestHandType hand)
                    cardValues = sum (map (rankScore . rank) (whichCardsScore hand))
                    multiplier = snd (handTypeValues $ bestHandType hand)

--------------------------------------------------------------------------------
-- Part 4: find the highest scoring hand of 5 cards out of n>=5 cards

highestScoringHand :: [Card] -> Hand
highestScoringHand cards = maximumBy (comparing scoreHand) validHands -- Select the combination with highest score
                        where
                            validHands = filter ((<= 5) . length) (subsequences cards) -- All combinations of hands with 5 cards or less


--------------------------------------------------------------------------------
-- Part 5: implement an AI for maximising score across 3 hands and 3 discards

-- Plays the 5 highest cards
simpleAI :: [Move] -> [Card] -> Move
simpleAI _ cards = Move Play fiveHighCards
                   where 
                    fiveHighCards = take 5 (orderCardsHighLow cards)

-- Plays the best 5 card hand possible WITHOUT discards
sensibleAI :: [Move] -> [Card] -> Move
sensibleAI _ cards = Move Play (highestScoringHand cards)

-- Plays the best 5 card hand possible WITH discards
-- STRATEGY: While there are discards remaining, do not play something less than a Straight.
-- When discarding, keep duplicates and discard the 5 cards with lowest ranks
-- For ThreeOfAKind and TwoPair, when discarding we are looking for a Poker or Full House
-- If there are 4 cards of the same suit, keep them and discard the 5 cards with lowest ranks of different suits to look for a flush

myAI :: [Move] -> [Card] -> Move
myAI prevMoves cards
 | discardedCount >= 3       = Move Play (highestScoringHand cards)  -- No more discards allowed, play the best hand
 | isRoyalFlush bestHand     = Move Play (highestScoringHand cards)
 | isStraightFlush bestHand  = Move Play (highestScoringHand cards)
 | isFourOfAKind bestHand    = Move Play (highestScoringHand cards)
 | isFullHouse bestHand      = Move Play (highestScoringHand cards)
 | isFlush bestHand          = Move Play (highestScoringHand cards)
 | isStraight bestHand       = Move Play (highestScoringHand cards)
 | isThreeOfAKind bestHand   = Move Discard (discard 4)
 | isTwoPair bestHand        = Move Discard (discard 4)
 | oneForFlush cards == 1    = Move Discard (discardFlush 5)
 | isPair bestHand           = Move Discard (discard 5)
 | isHighCard bestHand       = Move Discard (discard 5)
 where
    bestHand = highestScoringHand cards
    oneForFlush cards = length $ filter ((== 4) . length) (sameSuit cards) -- Detect if the hand has 4 cards of the same suit
    discard num = take num (orderCardsLowHigh $ concat notDuplicatedRanks) -- Selects cards to be discarded
                  where notDuplicatedRanks = filter ((< 2) . length) (sameRank cards)
    discardFlush num = take num $ (orderCardsLowHigh $ concat notDuplicatedSuits) -- Selects cards to be discarded to look for a Flush
                       where notDuplicatedSuits = filter ((< 4) . length) (sameSuit cards)
    discardedCount = length (filter isDiscard prevMoves)  -- Count how many discards have been made already


-- FEEDBACK
-- Best submission had 70 lines??? (packages)
-- Stack overflow, hackage, internet for abstractions

-- Part 1: check whether a played hand is a certain hand type

--contains :: Hand -> HandType -> Bool
--contains h ht =
-- let
--   rankOcurrences = Map.fromListWith (+) $ map ((,1) . rank) h     -- Make a touple (Two, 1)
--   suitOcurrences = Map.fromListWith (+) $ map ((,1) . suit) h     -- Make a touple (Clubs, 1)
-- in case ht of
--   None -> null h
--   Pair -> any (>2) rankOcurrences
--   TwoPair -> Map.size (Map.filter (>2) rankOcurrences) >= 2
--
--
--
--
--
--
--
--
--
--
--
--
--
--
--
--
--
--
--
--
--
--
--
--
--
--
--
--
--

