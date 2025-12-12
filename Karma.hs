module Karma where

  {-
      Karma.hs

      A Haskell implementation of the card game: Karma
      Includes core Karma rules, optional rule extensions and
      three types of bot, each with a different strategy
  -}

import System.Random
import Data.List
import Data.Maybe (listToMaybe)
import Control.Monad (when, unless)
import Control.Monad.State
import Data.Ord

-- Cards
data Suit = Clubs | Diamonds | Hearts | Spades
  deriving (Eq, Ord, Enum, Bounded, Show, Read)

data Rank = R2 | R3 | R4 | R5 | R6 | R7 | R8 | R9 | R10 | RJ | RQ | RK | RA
  deriving (Eq, Ord, Enum, Bounded, Show, Read)

data Card = Card { rank :: Rank, suit :: Suit }
  deriving (Eq, Ord, Show, Read)

type Deck = [Card]
type Pile = [Card]

fullDeck :: Deck
fullDeck = [Card r s | r <- [R2 .. RA], s <- [Clubs .. Spades]] -- Generates full deck of 52 cards

type PlayerId   = Int
type PlayerName = String

-- Player object
data Player = Player
  { pId       :: PlayerId
  , pName     :: PlayerName
  , hand      :: [Card]
  , faceUp    :: [Card]
  , faceDown  :: [Card]
  , finished :: Bool
  , strategy :: Int -- 0: Basic, 1: Sets, 2: Advanced
  } deriving (Show, Eq)


data GameState = GameState
  { players       :: [Player]    -- clockwise order
  , currentIx     :: Int         -- index into players
  , drawPile      :: Deck
  , discardPile   :: Pile
  , burnedPiles   :: [Pile]
  , rng           :: StdGen      -- random number generator
  , finishedOrder :: [PlayerId]
  , turnNumber :: Int
  , wasPileBurned :: Bool
  , wasPilePickedUp :: Bool
  , extensions    :: [Extension]
  , playDirection :: Int
  , mustPickupNext :: Bool -- 3 3s rule  
  } deriving (Show)

-- Different extension rules we can toggle
data Extension = ExtReverse8 | ExtThree3s | ExtNineClubs
  deriving (Eq, Ord, Show, Read)

--------------------------------------------------------------------------------
-- Step 1: Core Rules
-- The functions in step 1 represent the core rules of Karma, which other functions use to create the full game
--------------------------------------------------------------------------------
-- | Returns true if a given move is valid in the rules of Karma
legalPlay :: Maybe Card -> Card -> Bool

legalPlay Nothing _ = True

legalPlay (Just (Card R2 _)) _ = True

legalPlay (Just (Card bottomRank _)) (Card placedRank _)
  | placedRank == R2 || placedRank == R8 || placedRank == R10 = True
  | bottomRank == R7 = placedRank <= R7
  | bottomRank <= placedRank = True
  | otherwise = False

-- | Returns the list of legal moves within a list of cards
validPlays :: Maybe Card -> Deck -> Deck
validPlays Nothing deck = deck
validPlays bottom deck  = filter (legalPlay bottom) deck

-- | Returns the list of cards which will be dealt to the players upon starting a game
dealCards :: Int -> State GameState Deck
dealCards numOfPlayers = do
  currentState <- get

  let drawFromPile = drawPile currentState
  let numOfCards = 9 * numOfPlayers
  let cardsToDeal = take numOfCards (reverse drawFromPile)

  let newDrawPile = reverse (drop numOfCards (reverse drawFromPile))

  put currentState {drawPile = newDrawPile}

  return cardsToDeal

-- | Handles putting the discard pile into a players hand when they fail to make a legal play, also clears the discard
giveWastePileTo :: Player -> State GameState ()

giveWastePileTo selectedPlayer = do
  currentState <- get
  let cardsToGive = discardPile currentState

  let updatedPlayer = selectedPlayer { hand = hand selectedPlayer ++ cardsToGive }
  replacePlayer updatedPlayer

  modify (\s -> s { discardPile = [], wasPilePickedUp = True })

-- | Deals cards to a player at the end of their turn, so that they always have three hand cards
replenishCards :: Player -> State GameState ()

replenishCards selectedPlayer = do
  currentState <- get
  let currentDrawPile = drawPile currentState
  let handSize = length (hand selectedPlayer)

  if null currentDrawPile || handSize >= 3
    then return ()
    else do
      let nextCard = last currentDrawPile
      let newDrawPile = init currentDrawPile

      let currentListOfPlayers = players currentState

      let updatedPlayer = selectedPlayer {hand = hand selectedPlayer ++ [nextCard]}
      replacePlayer updatedPlayer
      modify (\s -> s {drawPile = newDrawPile})

      replenishCards updatedPlayer

-- | Shuffles a list of cards, so that they are in random order
shuffleDeck :: StdGen -> Deck -> Deck

-- Could possibly be better - Fisher-Yates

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
-- Step 2: Basic Player and Game Loop
-- Implements the most basic bot player strategy and running the game
--------------------------------------------------------------------------------

-- | Chooses the single lowest legal card for the bot player to play
basicStrategy :: State GameState Deck

basicStrategy = do
  currentState <- get
  let currentPlayer = players currentState !! currentIx currentState
  let currentHand = hand currentPlayer
  let currentDrawPile = drawPile currentState
  let currentDiscard = discardPile currentState
  let currentFaceUp = faceUp currentPlayer

  let topCard = topVisibleCard (discardPile currentState)

  -- If no hand cards
  if null currentHand then
    -- If there is no draw cards and you have no hand cards, you can play face up cards
    if null currentDrawPile && null currentHand && not (null currentFaceUp) then do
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
      -- Otherwise, there is nothing you can play legally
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

-- | Runs a players turn according to their strategy, also handles after-turn effects and advancing to the next player
applyStrategy :: State GameState ()

applyStrategy = do
  currentState <- get
  let currentPlayerIndex = currentIx currentState
  let playersList = players currentState
  let currentPlayer = playersList !! currentPlayerIndex
  let hasPlayerFinished = finished currentPlayer
  let enabledExtensions = extensions currentState

  unless hasPlayerFinished $ do
    -- Forced Pickup from 3 3s
    if ExtThree3s `elem` enabledExtensions && mustPickupNext currentState then do
      giveWastePileTo currentPlayer
      modify (\st -> st {wasPilePickedUp = True, mustPickupNext = False})
      return ()
    else do
      let currentDiscard = discardPile currentState
      let topCard = topVisibleCard (discardPile currentState)

      let currentStrategy = strategy currentPlayer

      cardsToPlay <-
        if currentStrategy == 0
          then basicStrategy
          else basicStrategySets

      -- Turn action
      if not (null cardsToPlay)
      then do
          -- Legal play from hand or face up
          let newDiscard = currentDiscard ++ cardsToPlay
          modify (\s -> s { discardPile = newDiscard })
          has4OAK <- checkFor4OAK
          Control.Monad.when (rank (last newDiscard) == R10 || has4OAK) $ modify (\s -> s { discardPile = [], burnedPiles = burnedPiles s ++ [newDiscard], wasPileBurned = True })

          newState <- get
          let numThrees = length (filter (\c -> rank c == R3) cardsToPlay)
          when (ExtThree3s `elem` enabledExtensions && numThrees == 3 && not (wasPileBurned newState)) $ do
            modify (\s -> s { mustPickupNext = True })

          when (ExtReverse8 `elem` enabledExtensions && any (\c -> rank c == R8) cardsToPlay) $ do
            modify (\s -> s { playDirection = negate (playDirection s) })

          when (ExtNineClubs `elem` enabledExtensions && any (\c -> rank c == R9 && suit c == Clubs) cardsToPlay) $ do
            nextActiveIndex <- nextActivePlayerIndex (currentIx newState) (currentIx newState)
            case nextActiveIndex of
              Just index -> do
                stealRandomCardFrom index
              Nothing -> return ()

          newState <- get
          let newPlayer = players newState !! currentIx newState
          Control.Monad.when (noMoreCards newPlayer && null (drawPile newState)) $ do
            modify (\s -> s {finishedOrder = finishedOrder s ++ [pId newPlayer]})
            let updatedPlayer = newPlayer {finished = True}
            replacePlayer updatedPlayer

      else if null (hand currentPlayer) && null (faceUp currentPlayer)
      then do
        if not (noMoreCards currentPlayer) then do
          chosenFaceDown <- chooseFaceDownCard currentPlayer

          let remainingFaceDown = filter (/= chosenFaceDown) (faceDown currentPlayer)
          let playerAfterRemoval = currentPlayer { faceDown = remainingFaceDown }
          replacePlayer playerAfterRemoval
          if legalPlay topCard chosenFaceDown
            then do
              -- Legal play from face down
              let newDiscard = currentDiscard ++ [chosenFaceDown]
              modify (\s -> s { discardPile = newDiscard })
              newState <- get
              Control.Monad.when (noMoreCards playerAfterRemoval && null (drawPile newState)) $ do
                modify (\s -> s { finishedOrder = finishedOrder s ++ [pId playerAfterRemoval] })
                let updatedPlayer = playerAfterRemoval { finished = True }
                replacePlayer updatedPlayer
            else do
              -- Illegal play from face down
              let newDiscard = currentDiscard ++ [chosenFaceDown]
              modify (\s -> s { discardPile = newDiscard, wasPilePickedUp = True})
              giveWastePileTo playerAfterRemoval
        else do
          newState <- get
          if null (drawPile newState) then do
            modify (\s -> s { finishedOrder = finishedOrder s ++ [pId currentPlayer] })
            let updatedPlayer = currentPlayer { finished = True }
            replacePlayer updatedPlayer
          else
            return ()
      else
        -- No legal plays from hand or face up

        -- Handling an illegal face up
        if null (hand currentPlayer) then do
          -- discardFaceUp is probably wrong, you should discard a set if possible
          discardFaceUp currentPlayer
          modify (\st -> st {wasPilePickedUp = True})
          giveWastePileTo currentPlayer
        else do
          modify (\st -> st {wasPilePickedUp = True})
          giveWastePileTo currentPlayer
      

    -- Replenish player's cards if they havent finished
    newState <- get
    let newPlayer = players newState !! currentIx newState
    unless (finished newPlayer) $
      replenishCards newPlayer

  -- Move to next player
  advanceToNextPlayer

-- | Runs player turns until the game is finished, outputs the winner
gameLoop :: State GameState String
gameLoop = do
  currentState <- get
  let numOfPlayers = length (players currentState)

  --Finishing the game
  if length (finishedOrder currentState) == numOfPlayers - 1 then do
    -- Player who got out first
    let winningPlayerId = head (finishedOrder currentState)
    let otherPlayerIds = tail (finishedOrder currentState)

    --Get the players names, output the input string
    let Just winningPlayer = find (\p -> pId p == winningPlayerId) (players currentState)
    let winningPlayerName = pName winningPlayer

    losingPlayerName <- findLosingPlayerName (players currentState)

    otherPlayerNames <- makeFinishingMessage otherPlayerIds

    -- Print the positions of other players

    let newMessage = "First winner: " ++ winningPlayerName ++ ", followed by, in this order: " ++ otherPlayerNames ++ " The loser is: " ++ losingPlayerName ++ "\n"

    return newMessage
  else do
    -- Start the next turn
    applyStrategy
    gameLoop

-- | Selects the player that will start the game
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
-- Step 3: Advanced bot and history
-- Implements a more advanced bot player that can play sets of cards, as well as a more informative game loop
--------------------------------------------------------------------------------

-- Chooses the largest set of legal cards for the bot player to play
basicStrategySets:: State GameState Deck

basicStrategySets = do
  currentState <- get
  let currentPlayer = players currentState !! currentIx currentState
  let currentHand = hand currentPlayer
  let currentDrawPile = drawPile currentState
  let currentDiscard = discardPile currentState
  let currentFaceUp = faceUp currentPlayer

  let topCard = topVisibleCard (discardPile currentState)

  -- If no hand cards
  if null currentHand then
    -- If there is no draw cards and you have no hand cards, you can play face up cards
    if null currentDrawPile && null currentHand && not (null currentFaceUp) then do

      -- Card(s) is/are taken from face-up cards
      let cardsToPlay = findLargestSet currentFaceUp

      -- If there is no set (only one card returned), we should instead just pick the lowest ranked card (basicStrategy)
      if length cardsToPlay == 1 then do
        let maybeCard = findLowestCardInDeck (validPlays topCard currentFaceUp)
        case maybeCard of
          -- If there is a valid card, return it
          Just card -> do
            let newFaceUp = filter (/= card) currentFaceUp
            let updatedPlayer = currentPlayer {faceUp = newFaceUp}
            replacePlayer updatedPlayer
            return [card]
          Nothing -> return []
      else do
        -- play the whole set from face-up
        let newFaceUp = foldl (flip delete) currentFaceUp cardsToPlay
        let updatedPlayer = currentPlayer { faceUp = newFaceUp }
        replacePlayer updatedPlayer
        return cardsToPlay

    else
      return []
  else do
    -- Card(s) is/are taken from hand
    let cardsToPlay = findLargestSet currentHand

    if length cardsToPlay == 1 then do
      let maybeCard = findLowestCardInDeck (validPlays topCard currentHand)
      case maybeCard of
        -- If there is a valid card, return it
        Just card -> do
          let newHand = filter (/= card) currentHand
          let updatedPlayer = currentPlayer {hand = newHand}
          replacePlayer updatedPlayer
          return [card]
        Nothing -> return []
    else do
      let newHand = foldl (flip delete) currentHand cardsToPlay
      let updatedPlayer = currentPlayer { hand = newHand }
      replacePlayer updatedPlayer
      return cardsToPlay


-- | Runs turns until the game is finished, prints information after each turn and the winning order of players
gameLoopWithHistory :: State GameState String

gameLoopWithHistory = do

  currentState <- get
  let numOfPlayers = length (players currentState)
  let isFirstTurn = turnNumber currentState == 1

  --Printing the starting player
  let startMessage =
        if isFirstTurn
        then "The starting player will be " ++ pName (players currentState !! currentIx currentState) ++ "\n"
        else ""

  firstTurnMessage <- if isFirstTurn
        then do
          let strat = strategy (players currentState !! currentIx currentState)
          -- Basic Strategy
          if strat == 0
          then do
            cardToPlay <- basicStrategyNoState
            return $ "The starting player will play: " ++ show cardToPlay ++ "\n"

          -- Basic Strategy Sets
          else if strat == 1
            then do
              cardsToPlay <- basicStrategySetsNoState
              return $ "The starting player will play: " ++ show cardsToPlay ++ "\n"

          -- Advanced strategy
            else do
                cardsToPlay <- smartStrategyNoState
                return $ "The starting player will play: " ++ show cardsToPlay ++ "\n"
        else return ""

  --Finishing the game
  if length (finishedOrder currentState) == numOfPlayers - 1 then do

    -- Player who got out first
    let winningPlayerId = head (finishedOrder currentState)
    let otherPlayerIds = tail (finishedOrder currentState)

    --Get the players names, output the input string
    let Just winningPlayer = find (\p -> pId p == winningPlayerId) (players currentState)
    let winningPlayerName = pName winningPlayer

    losingPlayerName <- findLosingPlayerName (players currentState)

    otherPlayerNames <- makeFinishingMessage otherPlayerIds

    -- Print the positions of other players

    let newMessage = "First winner: " ++ winningPlayerName ++ ", followed by, in this order: " ++ otherPlayerNames ++ " The loser is: " ++ losingPlayerName ++ "\n"

    return (startMessage ++ newMessage)
  else do
    -- Start the next turn

    -- Index of about to play player
    let aboutToPlayIndex = currentIx currentState
    applyStrategy

    -- State after turn played
    newState <- get

    -- Print player after their turn
    let playerToPrint = players newState !! aboutToPlayIndex
        hasPlayerFinished =
          if finished playerToPrint
          then "They have finished!"
          else "They are not finished yet!"
        playerMessage = "After " ++ pName playerToPrint ++ "'s turn: " ++ "\n" ++ "Hand: " ++ show (hand playerToPrint) ++ "\n" ++ ", Face-Up: " ++ show (faceUp playerToPrint) ++ "\n" ++ ", Face-Down: " ++ show (faceDown playerToPrint) ++ "\n" ++ hasPlayerFinished ++ "\n"

    -- Print discard pile state and if it was burned
    discardMessage <-
      if wasPileBurned newState then do
        modify (\s -> s { wasPileBurned = False })
        return "The discard pile was burned! It is now empty.\n"
      else if wasPilePickedUp newState then do
        modify (\s -> s { wasPilePickedUp = False })
        return "The discard pile was picked up! It is now empty.\n"
      else
        return $ "Current state of discard pile: "
          ++ show (discardPile newState) ++ "\n"

    modify (\s -> s { turnNumber = turnNumber s + 1 })
    restOfLog <- gameLoopWithHistory
    return (startMessage ++ firstTurnMessage ++ playerMessage ++ discardMessage ++ restOfLog)

-- Runs one full game, uses more detailed game loop function
runOneGameWithHistory :: IO ()

-- This should build a game with players that have different strategies
-- Two using basicStrategy and one using basicStrategySets

runOneGameWithHistory = do
  gen <- getStdGen

  let initialState = GameState {
    players = [],
    currentIx = 0,
    drawPile = fullDeck,
    discardPile = [],
    burnedPiles = [],
    rng = gen,
    finishedOrder = [],
    turnNumber = 1,
    wasPileBurned = False,
    wasPilePickedUp = False,
    extensions = [],
    playDirection = 1,
    mustPickupNext = False
  }

  let (result, finalState) = runState (buildInitialStateStep3 >> gameLoopWithHistory) initialState

  putStrLn result

-- | Runs one game, uses simple game loop function (Step 1 initial state)
playOneGame :: IO ()
playOneGame = do
  gen <- getStdGen

  let initialState = GameState {
    players = [],
    currentIx = 0,
    drawPile = fullDeck,
    discardPile = [],
    burnedPiles = [],
    rng = gen,
    finishedOrder = [],
    turnNumber = 1,
    wasPileBurned = False,
    wasPilePickedUp = False,
    extensions = [],
    playDirection = 1,
    mustPickupNext = False
  }

  let (result, finalState) = runState (buildInitialStateStep1 >> gameLoop) initialState

  putStrLn result

--------------------------------------------------------------------------------
-- Step 4: Rule Extensions
-- Implements optional rule extensions
-- Implementation of this step is dispersed throughout the code
--------------------------------------------------------------------------------

-- Runs a game, allows optional rule extensions to be added
playOneGameStep4 :: [Extension] -> IO ()

playOneGameStep4 exts = do
  gen <- getStdGen
  let initialState = GameState
        { players       = []
        , currentIx     = 0
        , drawPile      = []
        , discardPile   = []
        , burnedPiles   = []
        , rng           = gen
        , finishedOrder = []
        , turnNumber    = 1
        , wasPileBurned = False
        , wasPilePickedUp = False
        , extensions    = exts
        , playDirection = 1
        , mustPickupNext = False
        }

  let (result, _) = runState (buildInitialStateStep3 >> gameLoopWithHistory) initialState
  putStrLn result


--------------------------------------------------------------------------------
-- Step 5: Smart Player and Tournaments
-- Implements the most advanced bot, which uses heuristics to choose moves
-- Also implements tournament function to run multiple games
--------------------------------------------------------------------------------

-- | Uses various heuristic values to choose optimal moves
smartStrategy :: State GameState Deck

smartStrategy = do
  -- State data
  currentState <- get
  let currentPlayer = players currentState !! currentIx currentState
  let currentHand = hand currentPlayer
  let currentDrawPile = drawPile currentState
  let currentDiscard = discardPile currentState
  let currentExtensions = extensions currentState
  let currentFaceUp = faceUp currentPlayer

  let topCard = topVisibleCard (discardPile currentState)

  -- Get candidate cards

  -- If no hand cards
  if null currentHand then
    -- If there is no draw cards and you have no hand cards, you can play face up cards
    if null currentDrawPile && not (null currentFaceUp) then do

      -- Card(s) is/are taken from face-up cards
      possibleMoves <- getCandidateMoves currentFaceUp
      moveScores    <- scoreMoves possibleMoves 1 -- 1 for faceUp
      let bestMove   = getBestMove moveScores

      case getBestMove moveScores of
        Just bestMove -> do
          let newFaceUp = foldl (flip delete) currentFaceUp bestMove
          replacePlayer (currentPlayer { faceUp = newFaceUp })
          return bestMove
        Nothing ->
          return []

    else
      return []
  else do
    -- Card(s) is/are taken from hand
    possibleMoves <- getCandidateMoves currentHand
    moveScores    <- scoreMoves possibleMoves 0 -- 1 for hand
    let bestMove   = getBestMove moveScores

    case getBestMove moveScores of
      Just bestMove -> do
        let newHand = foldl (flip delete) currentHand bestMove
        replacePlayer (currentPlayer { hand = newHand })
        return bestMove
      Nothing ->
        return []

-- | Runs multiple games and returns the number of games won by each strategy
playTournament :: Int -> IO [(String, Int)]

playTournament numOfGames = do
  gen <- getStdGen

  let gens = makeGens numOfGames gen
      results = getResults gens

      basicWins = countWins 0 results
      setsWins  = countWins 1 results
      smartWins = countWins 2 results

      summary =
        [ ("Basic Strategy", basicWins)
        , ("Basic Strategy Sets", setsWins)
        , ("Smart Strategy", smartWins)
        ]

  return summary

--------------------------------------------------------------------------------
-- Helper Functions
--------------------------------------------------------------------------------

-- | Finds the lowest rank card over multiple decks
findLowestCardInDecks :: [Deck] -> Maybe Card

findLowestCardInDecks [] = Nothing
findLowestCardInDecks [deck] = findLowestCardInDeck deck

findLowestCardInDecks (deck:rest)
    | findLowestCardInDeck deck < lowestCard = findLowestCardInDeck deck
    | otherwise = lowestCard
    where
        lowestCard = findLowestCardInDecks rest

-- | Finds the lowest ranked card in a deck
findLowestCardInDeck :: Deck -> Maybe Card

findLowestCardInDeck deck =
  if null deck then Nothing else Just (minimum deck)

-- | Returns the hands of a list of players
getPlayerHands :: [Player] -> [Deck]

getPlayerHands [] = []
getPlayerHands [player] = [hand player]

getPlayerHands (player:rest) = hand player : getPlayerHands rest

-- | Returns a subset of a list of players, containing the players that hold the lowest ranked card across all hands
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

-- | Gets the index into the player list of a given player
positionInPlayers :: Player -> State GameState (Maybe Int)

positionInPlayers player = do
  currentState <- get
  return $ findIndex (== player) (players currentState)

-- | Chooses a random player from a list of players
chooseRandomPlayer :: [Player] -> State GameState Player

chooseRandomPlayer players = do
  currentState <- get

  let gen = rng currentState
  let (index, newGen) = randomR (0, length players - 1) gen
  let chosenPlayer = players !! index

  put currentState {rng = newGen}

  return chosenPlayer

-- | Replaces the current player (whose turn it is) with a new player (usually a modified current player)
replacePlayer :: Player -> State GameState ()

replacePlayer newPlayer = do
  currentState <- get
  let playerList = players currentState
  case findIndex (\p -> pId p == pId newPlayer) playerList of
    Just idx -> do
      let newPlayerList = take idx playerList ++ [newPlayer] ++ drop (idx + 1) playerList
      put currentState { players = newPlayerList }
    Nothing -> return ()

-- | Gives cards to all players until all their piles are full
distributeCards :: Deck -> State GameState ()

distributeCards cardsToDistribute  = do
  currentState <- get
  let nextCard = last cardsToDistribute
  let restOfCards = init cardsToDistribute
  let noMoreCards = null restOfCards
  let currentPlayer = players currentState !! currentIx currentState

  -- If the current player still needs cards
  if length (hand currentPlayer) < 3 || length (faceUp currentPlayer) < 3 || length (faceDown currentPlayer) < 3 then
    if length (faceDown currentPlayer) < 3 then do
        let newFaceDown = faceDown currentPlayer ++ [nextCard]
        let newPlayer = currentPlayer {faceDown = newFaceDown}
        replacePlayer newPlayer
        unless noMoreCards $ do
            distributeCards restOfCards
    else if length (faceUp currentPlayer) < 3 then do
        let newFaceUp = faceUp currentPlayer ++ [nextCard]
        let newPlayer = currentPlayer {faceUp = newFaceUp}
        replacePlayer newPlayer
        unless noMoreCards $ do
            distributeCards restOfCards
    else if length (hand currentPlayer) < 3 then do
        let newHand = hand currentPlayer ++ [nextCard]
        let newPlayer = currentPlayer {hand = newHand}
        replacePlayer newPlayer
        unless noMoreCards $ do
            distributeCards restOfCards
    else
        return ()
  else do
    modify (\s -> s {currentIx = currentIx s + 1})
    distributeCards cardsToDistribute


-- | Randomly chooses a face down card from a players face down cards
chooseFaceDownCard :: Player -> State GameState Card

chooseFaceDownCard player = do
  currentState <- get
  let gen = rng currentState

  let (cardIndex, newGen) = randomR (0, length (faceDown player) - 1) gen
  let chosenCard = faceDown player !! cardIndex

  put currentState {rng = newGen}
  return chosenCard


-- Check that the top of the discard is 4 of a kind
checkFor4OAK :: State GameState Bool

checkFor4OAK = do
  currentState <- get
  let currentDiscard = discardPile currentState
  let topCards = take 4 (reverse currentDiscard)
  if length topCards < 4 then
    return False
  else do
    let topCard = head topCards
    let filteredList = filter (\c -> rank c == rank topCard) topCards
    return (length filteredList == 4)


-- | Builds an initial state used by playOneGame (All players use basic strategy)
buildInitialStateStep1 :: State GameState ()

buildInitialStateStep1 = do
  -- For three players
  let player1 = Player {pId = 1, pName = "Alice", hand = [], faceUp = [], faceDown = [], finished = False, strategy=0}
  let player2 = Player {pId = 2, pName = "Bob", hand = [], faceUp = [], faceDown = [], finished = False, strategy=0}
  let player3 = Player {pId = 3, pName = "Cassidy", hand = [], faceUp = [], faceDown = [], finished = False, strategy=0}

  -- Creating the players list
  modify (\s -> s {players = [player1, player2, player3]})

  -- Creating the deck
  gen <- gets rng
  let playDeck = shuffleDeck gen fullDeck
  modify (\s -> s {drawPile = playDeck})

  -- Dealing cards
  cardsToDeal <- dealCards 3
  distributeCards cardsToDeal

  chooseStartingPlayer

-- | Builds an initial state used by runOneGameWithHistory (2 players use basic strategy, 1 player uses basic sets)
buildInitialStateStep3 :: State GameState ()

buildInitialStateStep3 = do
  -- For three players
  let player1 = Player {pId = 1, pName = "Alice", hand = [], faceUp = [], faceDown = [], finished = False, strategy=0}
  let player2 = Player {pId = 2, pName = "Bob", hand = [], faceUp = [], faceDown = [], finished = False, strategy=0}
  let player3 = Player {pId = 3, pName = "Cassidy", hand = [], faceUp = [], faceDown = [], finished = False, strategy=1}

  -- Creating the players list
  modify (\s -> s {players = [player1, player2, player3]})

  -- Creating the deck
  gen <- gets rng
  let playDeck = shuffleDeck gen fullDeck
  modify (\s -> s {drawPile = playDeck})

  -- Dealing cards
  cardsToDeal <- dealCards 3
  distributeCards cardsToDeal

  chooseStartingPlayer

-- | Builds a state for a tournament game (1 player using each strategy)
buildInitialStateTournament :: State GameState ()

buildInitialStateTournament = do
  -- For three players
  let player1 = Player {pId = 1, pName = "Alice", hand = [], faceUp = [], faceDown = [], finished = False, strategy=0}
  let player2 = Player {pId = 2, pName = "Bob", hand = [], faceUp = [], faceDown = [], finished = False, strategy=1}
  let player3 = Player {pId = 3, pName = "Cassidy", hand = [], faceUp = [], faceDown = [], finished = False, strategy=2}

  -- Creating the players list
  modify (\s -> s {players = [player1, player2, player3]})

  -- Creating the deck
  gen <- gets rng
  let playDeck = shuffleDeck gen fullDeck
  modify (\s -> s {drawPile = playDeck})

  -- Dealing cards
  cardsToDeal <- dealCards 3
  distributeCards cardsToDeal

  chooseStartingPlayer

-- | Returns true if a player has no more cards and false otherwise, used to check if they have finished
noMoreCards :: Player -> Bool

noMoreCards player
  | null (hand player) && null (faceUp player) && null (faceDown player) = True
  | otherwise = False

-- | Finds largest set of a players faceUp cards to discard and adds them to the discard pile
discardFaceUp :: Player -> State GameState ()

discardFaceUp player = do
  currentState <- get
  let faceUpCards = faceUp player
  let cardsToDiscard = findLargestSet faceUpCards

  modify (\s -> s {discardPile = discardPile currentState ++ cardsToDiscard})

-- | Finds largest set of equal cards in a list or cards
findLargestSet :: Deck -> Deck
findLargestSet [] = []
findLargestSet deck =
  maximumBy compareSets cardsByRank
  where
    cardsByRank =
      groupBy (\c1 c2 -> rank c1 == rank c2) $
      sortBy (comparing rank) deck

    compareSets set1 set2
      | length set1 > length set2 = GT
      | length set1 < length set2 = LT
      | otherwise =
          compare (rank (head set1)) (rank (head set2))

-- | Counts the number of times a card appears within a list of cards
countCard :: Card -> Deck -> Int
countCard _ [] = 0
countCard card deck = length (filter (== card) deck)

-- | Returns the cards that basicStrategy would return, but without altering state
basicStrategyNoState :: State GameState Deck

basicStrategyNoState = do
  currentState <- get
  let currentPlayer = players currentState !! currentIx currentState
  let currentHand = hand currentPlayer
  let currentDrawPile = drawPile currentState
  let currentDiscard = discardPile currentState
  let currentFaceUp = faceUp currentPlayer

  let topCard = topVisibleCard (discardPile currentState)

  -- If no hand cards
  if null currentHand then
    -- If there is no draw cards and you have no hand cards, you can play face up cards
    if null currentDrawPile && null currentHand && not (null currentFaceUp) then do
      -- Card is taken from face-up cards
      let maybeCard = findLowestCardInDeck (validPlays topCard currentFaceUp)
      case maybeCard of
        Just card -> do
          return [card]
        Nothing -> return []
    else
      -- Otherwise, there is nothing you can play legally
      return []
  else do
    -- Card is taken from hand
    let maybeCard = findLowestCardInDeck (validPlays topCard currentHand)
    case maybeCard of
        Just card -> do
          return [card]
        Nothing -> return []

-- | Returns the cards that basicStrategySets would return, but without altering state
basicStrategySetsNoState :: State GameState Deck

basicStrategySetsNoState = do
  currentState <- get
  let currentPlayer = players currentState !! currentIx currentState
  let currentHand = hand currentPlayer
  let currentDrawPile = drawPile currentState
  let currentDiscard = discardPile currentState
  let currentFaceUp = faceUp currentPlayer

  let topCard = topVisibleCard (discardPile currentState)

  -- If no hand cards
  if null currentHand then
    -- If there is no draw cards and you have no hand cards, you can play face up cards
    if null currentDrawPile && null currentHand && not (null currentFaceUp) then do

      -- Card(s) is/are taken from face-up cards
      let cardsToPlay = findLargestSet currentFaceUp

      -- If there is no set (only one card returned), we should instead just pick the lowest ranked card (basicStrategy)
      if length cardsToPlay == 1 then do
        let maybeCard = findLowestCardInDeck (validPlays topCard currentFaceUp)
        case maybeCard of
          -- If there is a valid card, return it
          Just card -> do
            return [card]
          Nothing -> return []
      else do
        return cardsToPlay
    else
      return []
  else do
    -- Card(s) is/are taken from hand
    let cardsToPlay = findLargestSet currentHand

    if length cardsToPlay == 1 then do
      let maybeCard = findLowestCardInDeck (validPlays topCard currentHand)
      case maybeCard of
        -- If there is a valid card, return it
        Just card -> do
          return [card]
        Nothing -> return []
    else do
      return cardsToPlay

-- | Takes the finishing order and composes a message of winning order
makeFinishingMessage :: [PlayerId] -> State GameState String

makeFinishingMessage [] = return ""

makeFinishingMessage (currentId:rest) = do
  currentState <- get
  let Just nextPlayer = find (\p -> pId p == currentId) (players currentState)
  let nextPlayerName = pName nextPlayer
  restOfMessage <- makeFinishingMessage rest
  return (nextPlayerName ++ ", " ++ restOfMessage)

-- | Finds the name of the losing player (last to finish)
findLosingPlayerName :: [Player] -> State GameState String

findLosingPlayerName [] = return ""

findLosingPlayerName (player:rest) = do
  currentState <- get
  if (pId player) `elem` (finishedOrder currentState)
    then findLosingPlayerName rest
    else return (pName player)

-- | Finds the top card of the discard pile, ignoring 8s
topVisibleCard :: Pile -> Maybe Card
topVisibleCard [] = Nothing
topVisibleCard pile
  | rank topCard == R8 = topVisibleCard restOfPile
  | rank topCard /= R8 = Just topCard
  where
    topCard = last pile
    restOfPile = init pile

-- | Set the current player to the next player according to turn direction
advanceToNextPlayer :: State GameState ()
advanceToNextPlayer = do
  currentState <- get

  nextPlayerIndex <- nextActivePlayerIndex (currentIx currentState) (currentIx currentState)

  case nextPlayerIndex of
    Just index -> do
      modify (\s -> s {currentIx = index})
    Nothing -> return ()


-- | Returns the index of the next active player according to play direction
nextActivePlayerIndex :: Int -> Int -> State GameState (Maybe Int)
nextActivePlayerIndex startIndex currentIndex = do
  currentState <- get
  let numOfPlayers = length (players currentState)

  let
    nextIndex = currentIndex + playDirection currentState
    nextPlayerIndex
      | nextIndex > length (players currentState) - 1 = 0
      | nextIndex < 0 = length (players currentState) - 1
      | otherwise = nextIndex
    
  if nextPlayerIndex == startIndex then
    return Nothing
  else if finished (players currentState !! nextPlayerIndex) then do
    nextActivePlayerIndex startIndex nextPlayerIndex
  else do
    return (Just nextPlayerIndex)


-- | Steal one random card from a player's hand and add it to the current players hand
stealRandomCardFrom :: Int -> State GameState ()
stealRandomCardFrom targetPlayerIndex = do
  currentState <- get
  let currentPlayer = players currentState !! currentIx currentState
      targetPlayer  = players currentState !! targetPlayerIndex
      gen           = rng currentState
      targetHand    = hand targetPlayer
  
  if null targetHand
    then return ()
    else do
      let (randomCardIndex, newGen) = randomR (0, length targetHand - 1) gen
          randomCard = targetHand !! randomCardIndex
          updatedCurrentPlayer = currentPlayer { hand = hand currentPlayer ++ [randomCard] }
          newTargetHand = take randomCardIndex targetHand ++ drop (randomCardIndex + 1) targetHand
          updatedTargetPlayer = targetPlayer { hand = newTargetHand }

      modify (\s -> s { rng = newGen })

      replacePlayer updatedCurrentPlayer
      replacePlayer updatedTargetPlayer

getCandidateMoves :: Deck -> State GameState [Deck]
getCandidateMoves deck = do
  currentState <- get
  let topCard = topVisibleCard (discardPile currentState)
      legalCards = validPlays topCard deck
      groups =
        groupBy (\c1 c2 -> rank c1 == rank c2) $
        sortBy (comparing rank) legalCards
  return (filter (not . null) groups)

scoreMoves :: [Deck] -> Int -> State GameState [(Deck, Int)]

scoreMoves [] _ = return []

scoreMoves (move:rest) playerPile = do
  currentState <- get
  let currentPlayer = players currentState !! currentIx currentState
      currentHand   = hand currentPlayer
      moveRank      = rank (head move)
      moveSize      = length move
      top3Card      = take 3 (reverse (discardPile currentState))
      discardPileSize = length (discardPile currentState)

      playingFromSize =
        if playerPile == 0
        then length (hand currentPlayer)
        else length (faceUp currentPlayer)

      -- Bigger sets are better
      baseScore = 10 * moveSize

      -- Don't use cards that can be played on anything immediately 
      freeCardPenalty =
        if (moveRank == R2 || moveRank == R8 || moveRank == R10)
           && moveSize < playingFromSize - 1 -- Unless they clear hand
        then (-10)
        else 0

      -- Don't use high cards early
      bigCardPenalty =
        if (moveRank == RK || moveRank == RQ || moveRank == RA)
           && moveSize < playingFromSize - 1 -- Unless they clear hand
        then (-5)
        else 0

      -- Burning big piles is good
      fOAKPossible =
        length top3Card == 3 &&
        all (\card -> rank card == moveRank) top3Card

      burnPileBonus =
        if moveRank == R10 || fOAKPossible
        then 10 * discardPileSize
        else 0

      -- Get rid of low cards
      lowCardBonus =
        case moveRank of
          R3 -> 6
          R4 -> 5
          R5 -> 4
          R6 -> 3
          _  -> 0

      -- Encourages emptying piles
      emptyPileBonus =
        if moveSize == playingFromSize
        then 20
        else 0

      -- Penalise breaking larger remaining sets
      remainingSameRank =
        length (filter (\c -> rank c == moveRank) currentHand) - moveSize

      breakSetPenalty =
        if remainingSameRank >= 2 && moveSize == 1
        then (-6)
        else 0

      totalScore =
        baseScore
        + freeCardPenalty
        + bigCardPenalty
        + burnPileBonus
        + lowCardBonus
        + emptyPileBonus
        + breakSetPenalty

  restScores <- scoreMoves rest playerPile
  return ((move, totalScore) : restScores)


getBestMove :: [(Deck, Int)] -> Maybe Deck
getBestMove [] = Nothing
getBestMove scoredMoves = Just (fst (maximumBy (comparing snd) scoredMoves))

getstrategyName :: Int -> String
getstrategyName 0 = "Basic Strategy"
getstrategyName 1 = "Basic Strategy Sets"
getstrategyName 2 = "Smart Strategy"
getstrategyName _ = "Error"

getWinnerStrategy :: State GameState (Maybe Int)
getWinnerStrategy = do
  currentState <- get
  case finishedOrder currentState of
    [] -> return Nothing
    (winnerId:_) -> do
      let winningPlayer = find (\p -> pId p == winnerId) (players currentState)
      case winningPlayer of
        Just player -> return (Just (strategy player))
        Nothing -> return Nothing

-- | Runs one full game and returns the final GameState for tournament purposes
runOneTournamentGame :: StdGen -> GameState
runOneTournamentGame gen =
  let initialState = GameState
        { players         = []
        , currentIx       = 0
        , drawPile        = fullDeck
        , discardPile     = []
        , burnedPiles     = []
        , rng             = gen
        , finishedOrder   = []
        , turnNumber      = 1
        , wasPileBurned   = False
        , wasPilePickedUp = False
        , extensions      = []
        , playDirection   = 1
        , mustPickupNext  = False
        }

      (_, finalState) =
        runState (buildInitialStateTournament >> gameLoopWithHistory) initialState
  in
    finalState

-- Makes different rng for each game in a tournament
makeGens :: Int -> StdGen -> [StdGen]
makeGens n gen
  | n <= 0    = []
  | otherwise =
      let (_, nextGen) = split gen
      in gen : makeGens (n - 1) nextGen


-- Runs tournament games and gets the strategy of the winner
getResults :: [StdGen] -> [Maybe Int]
getResults [] = []
getResults (game:rest) =
  let finalState = runOneTournamentGame game
      winnerStrat = evalState getWinnerStrategy finalState
  in winnerStrat : getResults rest


-- Counts how many games each strategy won
countWins :: Int -> [Maybe Int] -> Int
countWins _ [] = 0
countWins strat (r:rs)
  | r == Just strat = 1 + countWins strat rs
  | otherwise       = countWins strat rs

-- | Returns what smartStrategy would without altering state
smartStrategyNoState :: State GameState Deck

smartStrategyNoState = do
  currentState <- get
  let currentPlayer = players currentState !! currentIx currentState
  let currentHand = hand currentPlayer
  let currentDrawPile = drawPile currentState
  let currentDiscard = discardPile currentState
  let currentExtensions = extensions currentState
  let currentFaceUp = faceUp currentPlayer

  let topCard = topVisibleCard (discardPile currentState)

  -- If no hand cards
  if null currentHand then
    -- If there is no draw cards and you have no hand cards, you can play face up cards
    if null currentDrawPile && not (null currentFaceUp) then do

      -- Card(s) is/are taken from face-up cards
      possibleMoves <- getCandidateMoves currentFaceUp
      moveScores    <- scoreMoves possibleMoves 1 -- 1 for faceUp
      let bestMove   = getBestMove moveScores

      case getBestMove moveScores of
        Just bestMove -> do
          return bestMove
        Nothing ->
          return []

    else
      return []
  else do
    -- Card(s) is/are taken from hand
    possibleMoves <- getCandidateMoves currentHand
    moveScores    <- scoreMoves possibleMoves 0 -- 1 for hand
    let bestMove   = getBestMove moveScores

    case getBestMove moveScores of
      Just bestMove -> do
        return bestMove
      Nothing ->
        return []

main :: IO ()
main = playTournament 15 >>= print
