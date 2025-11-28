module LegalPlayTest where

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
    testLegalPlay :: IO ()
    testLegalPlay = do
        -- Empty pile tests
        putStrLn "Testing empty pile plays:"
        print $ legalPlay Nothing testCard2  -- Should be True
        print $ legalPlay Nothing testCardA  -- Should be True
    
    -- Special card tests
        putStrLn "\nTesting special cards (2,8,10):"
        print $ legalPlay (Just testCardK) testCard2   -- Should be True (2 can play on anything)
        print $ legalPlay (Just testCardK) testCard8   -- Should be True (8 can play on anything)
        print $ legalPlay (Just testCardK) testCard10  -- Should be True (10 can play on anything)
    
    -- Normal rank tests
        putStrLn "\nTesting normal rank rules:"
        print $ legalPlay (Just testCard5) testCard4  -- Should be True (K > 5)
        print $ legalPlay (Just testCardK) testCard5  -- Should be False (5 < K)
        print $ legalPlay (Just testCard5) testCard4  -- Should be True (equal ranks allowed)

    testCard2  = Card R2 Spades
    testCard5  = Card R5 Hearts
    testCard8  = Card R8 Diamonds
    testCard10 = Card R10 Clubs
    testCardK  = Card RK Hearts
    testCardA  = Card RA Spades
    testCard4  = Card R4 Spades

    legalPlay :: Maybe Card -> Card -> Bool

    legalPlay Nothing placedCard = True

    legalPlay (Just (Card bottomRank bottomSuit)) (Card placedRank placedSuit)
      | placedRank == R2 || placedRank == R8 || placedRank == R10 = True
      | bottomRank <= placedRank = True
      | otherwise = False