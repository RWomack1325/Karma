module KarmaBrief where

import System.Random
import Data.List
import Control.Monad.State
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

  let updatedPlayer = selectedPlayer {hand = hand selectedPlayer ++ cardsToGive}
  replacePlayer updatedPlayer

  put currentState {discardPile = [Nothing]}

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

      let updatedPlayer = selectedPlayer {hand = hand selectedPlayer ++ [nextCard]}
      replacePlayer updatedPlayer
      put currentState {drawPile = newDrawPile}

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
  let currentDrawPile = drawPile currentState
  let currentFaceUp = faceUp currentPlayer

  let topCard = last currentDrawPile

  if null currentHand || null (validPlays topCard currentHand) then
    if null currentDrawPile && null currentHand && not null currentFaceUp then do
      -- Card is taken from face-up cards
      let maybeCard = findLowestCardInDeck (validPlays topCard currentFaceUp)
      case maybeCard of
        Just card -> do
          let newFaceUp = filter (/= card) currentFaceUp
          let updatedPlayer = currentPlayer {faceUp = newFaceUp}
          replacePlayer updatedPlayer
          return [card]
        Nothing -> return []
    else
      return []
  else do
    -- Card is taken from hand
    let maybeCard = findLowestCardInDeck (validPlays topCard currentHand)
    case maybeCard of
        Just card -> do
          let newHand = filter (/= card) currentHand
          let updatedPlayer = currentPlayer {hand = newHand}
          replacePlayer updatedPlayer
          return [card]
        Nothing -> return []


applyStrategy :: State GameState ()

applyStrategy = do
  currentState <- get
  let currentPlayerIndex = currentIx currentState
  let playersList = players currentState
  let currentPlayer = playersList !! currentPlayerIndex
  let currentDiscard = discardPile currentState
  let topCard = last currentDiscard

  cardsToPlay <- basicStrategy

  -- Turn action
  if not (null cardsToPlay)
  then do
      let newDiscard = currentDiscard ++ cardsToPlay
      modify (\s -> s { discardPile = newDiscard })
      has4OAK <- checkFor4OAK
      if rank (last newDiscard) == R10 || has4OAK then
        modify (\s -> s { discardPile = [], burnedPiles = burnedPiles s ++ [newDiscard] })
      else
        return ()

  else if null (hand currentPlayer) && null (faceUp currentPlayer)
  then do
      chosenFaceDown <- chooseFaceDownCard currentPlayer
      if legalPlay (Just topCard) chosenFaceDown
      then do
          let newDiscard = currentDiscard ++ [chosenFaceDown]
          modify (\s -> s { discardPile = newDiscard })
      else do
          let newDiscard = currentDiscard ++ [chosenFaceDown]
          modify (\s -> s { discardPile = newDiscard })
          has4OAK <- checkFor4OAK
          if rank (last newDiscard) == R10 || has4OAK then
            modify (\s -> s { discardPile = [], burnedPiles = burnedPiles s ++ [newDiscard]  })
          else
            giveWastePileTo currentPlayer
  else
      giveWastePileTo currentPlayer

  -- Possibly replenish cards
  replenishCards currentPlayer

  -- Move to next player
  let nextPlayerIndex =
        if currentPlayerIndex == length playersList - 1
        then 0
        else currentPlayerIndex + 1
  modify (\s -> s { currentIx = nextPlayerIndex })





gameLoop :: State GameState String

chooseStartingPlayer :: State GameState ()

chooseStartingPlayer = do
  currentState <- get
  let playersList = players currentState
  let possibleStartingPlayers = findLowestPlayers playersList

  if length possibleStartingPlayers == 1 then do
    let chosenPlayer = head possibleStartingPlayers
    chosenPlayerIndex <- positionInPlayers chosenPlayer
    case chosenPlayerIndex of
      Just idx -> put currentState {currentIx = idx}
      Nothing -> return ()
  else do
    chosenPlayer <- chooseRandomPlayer possibleStartingPlayers
    chosenPlayerIndex <- positionInPlayers chosenPlayer
    case chosenPlayerIndex of
        Just idx -> put currentState {currentIx = idx}
        Nothing -> return ()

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

-- Finds the lowest rank card over multiple decks
findLowestCardInDecks :: [Deck] -> Maybe Card

findLowestCardInDecks [] = Nothing
findLowestCardInDecks [deck] = findLowestCardInDeck deck

findLowestCardInDecks (deck:rest)
    | findLowestCardInDeck deck < lowestCard = findLowestCardInDeck deck
    | otherwise = lowestCard
    where
        lowestCard = findLowestCardInDecks rest

-- Finds the lowest ranked card in a deck
findLowestCardInDeck :: Deck -> Maybe Card

findLowestCardInDeck deck =
  let filteredDeck = filter (\c -> rank >= R3) deck
  in if null filteredDeck then Nothing else Just (minimum filteredDeck)

-- Returns the hands of a list of players
getPlayerHands :: [Player] -> [Deck]

getPlayerHands [] = []
getPlayerHands [player] = [hand player]

getPlayerHands (player:rest) = hand player : getPlayerHands rest

-- Returns a subset of a list of players, containing the players that hold the lowest ranked card across all hands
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

positionInPlayers :: Player -> State GameState (Maybe Int)

positionInPlayers player = do
  currentState <- get
  return $ findIndex (== player) (players currentState)

chooseRandomPlayer :: [Player] -> State GameState Player

chooseRandomPlayer players = do
  currentState <- get

  let gen = rng currentState
  let (index, newGen) = randomR (0, length players - 1) gen
  let chosenPlayer = players !! index

  put currentState {rng = newGen}

  return chosenPlayer

replacePlayer :: Player -> State GameState ()

replacePlayer newPlayer = do
  currentState <- get
  let playerIndex = currentIx currentState
  let playerList = players currentState

  let (xs, y:ys) = splitAt playerIndex playerList
  let newPlayerList = xs ++ (newPlayer : ys)

  put currentState {players = newPlayerList}

chooseFaceDownCard :: Player -> State GameState Card

chooseFaceDownCard player = do
  currentState <- get
  let gen = rng currentState
  let (cardIndex, newGen) = randomR (0, length (faceDown player) - 1) gen
  let chosenCard = (faceDown player) !! cardIndex

  put currentState {rng = newGen}
  return chosenCard

-- Check that the top of the discard is 4 of a kind
checkFor4OAK :: State GameState Bool

checkFor4OAK = do
  currentState <- get
  let currentDiscard = discardPile currentState
  let topCards = take 4 (reverse currentDiscard)
  let topCard = head topCards
  let filteredList = filter (== topCard) topCards

  if length filteredList == 4 then
    return True
  else
    return False




-- Burn the discard