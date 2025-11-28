module KarmaBrief where

import System.Random
import Data.List
--import Control.Monad.State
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
  } deriving (Show)


-- Different extension rules we can toggle
data Extension = ExtReverse8 | ExtThree3s | ExtNineClubs
  deriving (Eq, Show)

--------------------------------------------------------------------------------
-- Step 1 
--------------------------------------------------------------------------------
-- Accepts a card and a card to be placed on top of it, returns true if the held card is allowed to be placed
legalPlay :: Maybe Card -> Card -> Bool

legalPlay Nothing placedCard = True

legalPlay (Just (Card bottomRank bottomSuit)) (Card placedRank placedSuit)
  | placedRank == 2 || placedRank == 8 || placedRank == 10 = True
  | bottomRank <= placedRank = True
  | otherwise = False

-- Accepts a card and a list of cards, returns the subset of the cards allowed to be placed atop the single card
validPlays :: Maybe Card -> Deck -> Deck

validPlays Nothing deck = deck
validPlays (Just (Card bottomRank bottomSuit)) [] = []

validPlays (Just (Card bottomRank bottomSuit)) (Card heldRank heldSuit:xs)
  | heldRank >= bottomRank = Card heldRank heldSuit : validPlays (Just (Card bottomRank bottomSuit)) xs
  | otherwise = validPlays (Just (Card bottomRank bottomSuit)) xs

dealCards :: Int -> State GameState Deck

dealCards numOfPlayers = do
  currentState <- get

  let drawFromPile = drawPile currentState
  let numOfCards = 9 * numOfPlayers

  let cardsToDeal = take numOfCards (reverse drawFromPile)

  let newDrawPile = reverse (drop numOfCards (reverse drawFromPile))

  put currentState {drawPile = newDrawPile}

  return cardsToDeal

giveWastePileTo :: Player -> State GameState ()

giveWastePileTo selectedPlayer = do
  currentState <- get

  let cardsToGive = discardPile currentState
  let currentListOfPlayers = players currentState

  let (xs, y:ys) = splitAt (currentIx currentState) currentListOfPlayers

  let updatedPlayer = selectedPlayer {hand = hand selectedPlayer ++ cardsToGive}

  let newPlayerList = xs ++ ([updatedPlayer] ++ tail ys)

  put currentState {discardPile = [Nothing], players = newPlayerList}

replenishCards :: Player -> State GameState ()

replenishCards selectedPlayer = do
  currentState <- get
  let currentDrawPile = drawPile currentState
  let handSize = length (hand selectedPlayer)

  if currentDrawPile == [Nothing] || handSize >= 3
    then return ()
    else do
      let nextCard = last currentDrawPile
      let newDrawPile = init currentDrawPile

      let currentListOfPlayers = players currentState

      let (xs, y:ys) = splitAt (currentIx currentState) currentListOfPlayers
      let updatedPlayer = selectedPlayer {hand = hand selectedPlayer ++ [nextCard]}
      let newPlayerList = xs ++ (updatedPlayer : ys)

      put currentState {drawPile = newDrawPile, players = newPlayerList}

      replenishCards updatedPlayer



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

--------------------------------------------------------------------------------
-- Step 2 
--------------------------------------------------------------------------------
basicStrategy :: State GameState Deck

basicStrategy = do
  currentState <- get
  let currentPlayer = players currentState !! currentIx currentState
  let currentHand = hand currentPlayer

  if null currentHand || null (validPlays currentHand) then
    return ()
    else do
  -- If player has hand cards, they should pick the lowest legal card
  -- If the players hand is empty, the draw pile is empty and they have face up cards, they should choose the lowest one

applyStrategy :: State GameState ()

gameLoop :: State GameState String

chooseStartingPlayer :: State GameState ()

-- Search the deck of each player for a 3
-- If only one player has a 3, they are the starting player 
-- If multiple players hold a 3, randomly choose a player among them
-- If no-one holds a 3, repeat this process for 4,5,6,etc until a player is chosen

chooseStartingPlayer = do
  currentState <- get
  let playersList = players currentState
  let possibleStartingPlayers = findLowestPlayers playersList

  -- Helper functions written, need to decide which of the players to select
  put currentState {currentIx = chosenPlayerIndex}









--------------------------------------------------------------------------------
-- Step 3 
--------------------------------------------------------------------------------
basicStrategySets:: State GameState Deck

gameLoopWithHistory :: State GameState String

runOneGameWithHistory :: IO ()

--------------------------------------------------------------------------------
-- Step 4 
--------------------------------------------------------------------------------
playOneGameStep4 :: [Extension] -> IO ()

--------------------------------------------------------------------------------
-- Step 5 — Smart Player and Tournaments
--------------------------------------------------------------------------------
smartStrategy :: State GameState Deck

playTournament :: Int -> IO [(String, Int)]

--------------------------------------------------------------------------------
-- Helper Functions
--------------------------------------------------------------------------------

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
  
convertDeckToRanks :: Deck -> [Rank]

convertDeckToRanks [] = []
convertDeckToRanks [card] = [rank card]

convertDeckToRanks (card:xs) =
  [rank card] : convertDeckToRanks xs
