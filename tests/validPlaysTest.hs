module ValidPlaysTest where

    import System.Random 
    import Data.List 
    import Data.Ord 
    import Data.Bool (Bool(True, False))


    -- Cards
    data Suit = Clubs | Diamonds | Hearts | Spades
      deriving (Eq, Ord, Enum, Bounded, Show, Read)

    data Rank = R2 | R3 | R4 | R5 | R6 | R7 | R8 | R9 | R10 | RJ | RQ | RK | RA
      deriving (Eq, Ord, Enum, Bounded, Show, Read)

    data Card = Card { rank :: Rank, suit :: Suit }
      deriving (Eq, Show, Read)

    type Deck = [Card]
    type Pile = [Card]  

    -- Players
    type PlayerId   = Int
    type PlayerName = String

    data Player = Player
      { pId       :: PlayerId
      , pName     :: PlayerName
      , hand      :: [Card]
      , faceUp    :: [Card]
      , faceDown  :: [Card]
      }

    -- Test cases for legalPlay
    testValidPlays :: IO ()
    testValidPlays = do
        print $ validPlays Nothing testDeck1  -- Should return whole deck
        print $ validPlays (Just testCard2) []  -- Should return an empty deck

        print $ validPlays (Just testCardK) testDeck1  -- Should all accept testCard5
        print $ validPlays (Just testCard8) [testCard4, testCard3, testCardK]  -- Should return an empty deck


    testCard2  = Card R2 Spades
    testCard5  = Card R5 Hearts
    testCard8  = Card R8 Diamonds
    testCard10 = Card R10 Clubs
    testCardK  = Card RK Hearts
    testCardA  = Card RA Spades
    testCard4  = Card R4 Spades
    testCard3 = Card R3 Spades

    -- All cards in this deck can be played on anything, except testCard5
    testDeck1 = [testCard2, testCard8, testCard10, testCard5]
    testDeck2 = [testCard4, testCard8, testCard10, testCard5]

    legalPlay :: Maybe Card -> Card -> Bool

    legalPlay Nothing placedCard = True

    legalPlay (Just (Card bottomRank bottomSuit)) (Card placedRank placedSuit)
      | placedRank == R2 || placedRank == R8 || placedRank == R10 = True
      | bottomRank <= placedRank = True
      | otherwise = False
    
    validPlays :: Maybe Card -> Deck -> Deck

    validPlays Nothing deck = deck
    validPlays (Just (Card bottomRank bottomSuit)) [] = []

    validPlays (Just (Card bottomRank bottomSuit)) (Card heldRank heldSuit:xs)
      | legalPlay (Just (Card bottomRank bottomSuit)) (Card heldRank heldSuit)  = Card heldRank heldSuit : validPlays (Just (Card bottomRank bottomSuit)) xs
      | otherwise = validPlays (Just (Card bottomRank bottomSuit)) xs