module TestFindLowestPlayer where

-- Basic card definitions so this file parses
data Suit = Clubs | Diamonds | Hearts | Spades
  deriving (Eq, Ord, Show, Read)

data Rank = R2 | R3 | R4 | R5 | R6 | R7 | R8 | R9 | R10 | RJ | RQ | RK | RA
  deriving (Eq, Ord, Show, Read)

data Card = Card Rank Suit
  deriving (Eq, Ord, Show, Read)

type Deck = [Card]

-- Player type
data Player = Player
  { pId       :: PlayerId
  , pName     :: PlayerName
  , hand      :: [Card]
  , faceUp    :: [Card]
  , faceDown  :: [Card]
  }
  deriving (Show)


-- Example PlayerId and PlayerName types
type PlayerId = Int
type PlayerName = String


-- Test function
testFindLowestPlayers :: IO ()
testFindLowestPlayers = do
    print $ findLowestPlayers testPlayers


-- Test Players
player1 :: Player
player1 = Player
  { pId      = 1
  , pName    = "Alice"
  , hand     = [Card R5 Hearts, Card R7 Spades, Card R9 Clubs]
  , faceUp   = [Card R3 Diamonds]
  , faceDown = [Card RQ Clubs]
  }

player2 :: Player
player2 = Player
  { pId      = 2
  , pName    = "Bob"
  , hand     = [Card R2 Diamonds, Card R10 Clubs, Card RJ Hearts]
  , faceUp   = [Card R6 Spades]
  , faceDown = [Card R8 Hearts]
  }

player3 :: Player
player3 = Player
  { pId      = 3
  , pName    = "Charlie"
  , hand     = [Card R3 Spades, Card R4 Diamonds, Card R8 Clubs]
  , faceUp   = [Card R9 Hearts]
  , faceDown = [Card RA Spades]
  }

player4 :: Player
player4 = Player
  { pId      = 4
  , pName    = "Diana"
  , hand     = [Card R2 Spades, Card RK Hearts, Card RA Diamonds]
  , faceUp   = [Card R7 Clubs]
  , faceDown = [Card R5 Spades]
  }


-- List of all test players
testPlayers :: [Player]
testPlayers =
  [ player1
  , player2
  , player3
  , player4
  ]

findLowestCardInDecks :: [Deck] -> Maybe Card

findLowestCardInDecks [] = Nothing
findLowestCardInDecks [deck] = findLowestCardInDeck deck

findLowestCardInDecks (deck:rest)
    | findLowestCardInDeck deck < lowestCard = findLowestCardInDeck deck
    | otherwise = lowestCard
    where
        lowestCard = findLowestCardInDecks rest

findLowestCardInDeck :: Deck -> Maybe Card

findLowestCardInDeck [] = Nothing
findLowestCardInDeck [card] = Just card

findLowestCardInDeck (card:rest)
  | Just card < lowestCard = Just card
  | otherwise = lowestCard
  where
    lowestCard = findLowestCardInDeck rest

getPlayerHands :: [Player] -> [Deck]

getPlayerHands [] = []
getPlayerHands [player] = [hand player]

getPlayerHands (player:rest) = hand player : getPlayerHands rest


findLowestPlayers :: [Player] -> [Player]

findLowestPlayers [] = []
findLowestPlayers [player] = [player]

findLowestPlayers (player:rest) = let
    playerHands = getPlayerHands (player:rest)
    lowestCard = findLowestCardInDecks playerHands
    in
        if findLowestCardInDeck (hand player) == lowestCard then
            player : findLowestPlayers rest
        else
            findLowestPlayers rest