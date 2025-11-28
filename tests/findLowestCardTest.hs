
-- Basic card definitions so this file parses
data Suit = Clubs | Diamonds | Hearts | Spades
  deriving (Eq, Ord, Show, Read)

data Rank = R2 | R3 | R4 | R5 | R6 | R7 | R8 | R9 | R10 | RJ | RQ | RK | RA
  deriving (Eq, Ord, Show, Read)

data Card = Card Rank Suit
  deriving (Eq, Ord, Show, Read)

type Deck = [Card]

type PlayerId   = Int
type PlayerName = String

data Player = Player
  { pId       :: PlayerId
  , pName     :: PlayerName
  , hand      :: [Card]
  , faceUp    :: [Card]
  , faceDown  :: [Card]
  }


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
