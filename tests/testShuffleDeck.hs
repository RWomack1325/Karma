module TestShuffleDeck where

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

      -- Game state 
    data GameState = GameState
      { players       :: [Player]    -- clockwise order
      , currentIx     :: Int         -- index into players
      , drawPile      :: Deck
      , discardPile   :: Pile
      , burnedPiles   :: [Pile]
      , rng           :: StdGen      -- random number generator
      , finishedOrder :: [PlayerId]
      }

    -- Test cases for legalPlay
    testShuffleDeck :: IO ()
    testShuffleDeck = do
        gen <- getStdGen
        print $ shuffleDeck gen []   
        print $ shuffleDeck gen testDeck1   
        print $ shuffleDeck gen testDeck2
        print $ shuffleDeck gen testDeck3 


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

    testDeck3 = [testCard4, testCard8, testCard10, testCard5, testCard3, testCardA, testCardK]

    shuffleDeck :: StdGen -> Deck -> Deck

    shuffleDeck _ [] = []
    shuffleDeck _ [x] = [x]

    shuffleDeck gen deck = let
      (randomIndex, newGen) = randomR (0, length deck - 1) gen
      selectedCard = deck !! randomIndex
      (xs,ys) = splitAt randomIndex deck 
      newDeck = xs ++ tail ys
      in
        selectedCard : shuffleDeck newGen newDeck