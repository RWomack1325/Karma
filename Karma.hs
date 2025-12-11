module KarmaBrief where

import System.Random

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
fullDeck = [Card r s | r <- [R2 .. RA], s <- [Clubs .. Spades]]

type PlayerId   = Int
type PlayerName = String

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
  , mustPickupNext :: Bool     
  } deriving (Show)

-- Different extension rules we can toggle
data Extension = ExtReverse8 | ExtThree3s | ExtNineClubs
  deriving (Eq, Ord, Show, Read)

--------------------------------------------------------------------------------
-- Step 1 
--------------------------------------------------------------------------------
-- Accepts a card and a card to be placed on top of it, returns true if the held card is allowed to be placed
legalPlay :: Maybe Card -> Card -> Bool

legalPlay Nothing _ = True

legalPlay (Just (Card R2 _)) _ = True

legalPlay (Just (Card bottomRank _)) (Card placedRank _)
  | placedRank == R2 || placedRank == R8 || placedRank == R10 = True
  | bottomRank == R7 = placedRank <= R7
  | bottomRank <= placedRank = True
  | otherwise = False

validPlays :: Maybe Card -> Deck -> Deck
validPlays Nothing deck = deck
validPlays bottom deck  = filter (legalPlay bottom) deck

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

  let updatedPlayer = selectedPlayer { hand = hand selectedPlayer ++ cardsToGive }
  replacePlayer updatedPlayer

  modify (\s -> s { discardPile = [], wasPilePickedUp = True })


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
-- Step 2 
--------------------------------------------------------------------------------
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


applyStrategy :: State GameState ()
applyStrategy = do
  st <- get
  let currentPlayerIndex = currentIx st
      playersList        = players st
      currentPlayer      = playersList !! currentPlayerIndex
      hasPlayerFinished  = finished currentPlayer

  -- 1. Forced pickup from ExtThree3s
  if mustPickupNext st && not hasPlayerFinished
    then do
      -- Next player must pick up entire discard pile
      giveWastePileTo currentPlayer
      modify (\s -> s { mustPickupNext = False })
      -- No normal turn; go straight to next player
      advanceToNextPlayer
    else do
      -- 2. Normal turn, unless they're already finished
      unless hasPlayerFinished $ do
        st1 <- get
        let currentPlayer1  = players st1 !! currentIx st1
            currentDiscard  = discardPile st1
            topCard         = topVisibleCard currentDiscard
            currentStrategy = strategy currentPlayer1

        -- choose cards to play
        cardsToPlay <-
          if currentStrategy == 0
            then basicStrategy
            else basicStrategySets

        if not (null cardsToPlay)
          then do
            -- Legal play from hand or face-up
            st2 <- get
            let currentDiscard2 = discardPile st2
                newDiscard      = currentDiscard2 ++ cardsToPlay

            modify (\s -> s { discardPile = newDiscard })

            -- Burning: 10 or 4-of-a-kind
            has4OAK <- checkFor4OAK
            when (rank (last newDiscard) == R10 || has4OAK) $
              modify (\s -> s { discardPile    = []
                              , burnedPiles   = burnedPiles s ++ [newDiscard]
                              , wasPileBurned = True
                              })

            -- Extension logic
            exts <- gets extensions

            -- ExtReverse8: any 8 reverses direction
            when (ExtReverse8 `elem` exts &&
                  any ((== R8) . rank) cardsToPlay) $
              modify (\s -> s { playDirection = negate (playDirection s) })

            -- ExtNineClubs: 9♣ steals a random card from next active player
            when (ExtNineClubs `elem` exts &&
                  any (\c -> rank c == R9 && suit c == Clubs) cardsToPlay) $ do
              mIx <- nextActivePlayerIndex
              case mIx of
                Just victimIx -> stealRandomCardFrom victimIx
                Nothing       -> return ()

            -- ExtThree3s: exactly three 3s and pile not burned -> next player must pick up
            stAfter <- get
            let numThreesPlayed = length (filter ((== R3) . rank) cardsToPlay)
            when (ExtThree3s `elem` exts &&
                  numThreesPlayed == 3 &&
                  not (wasPileBurned stAfter)) $
              modify (\s -> s { mustPickupNext = True })

            -- Check if current player has finished after all effects
            st3 <- get
            let currentPlayer3 = players st3 !! currentIx st3
            when (noMoreCards currentPlayer3 && null (drawPile st3)) $ do
              modify (\s -> s { finishedOrder = finishedOrder s ++ [pId currentPlayer3] })
              let updatedPlayer = currentPlayer3 { finished = True }
              replacePlayer updatedPlayer

          else do
            -- 3. No legal plays from hand or face-up
            stNoPlay <- get
            let p       = players stNoPlay !! currentIx stNoPlay
                topCard = topVisibleCard (discardPile stNoPlay)

            if null (hand p) && null (faceUp p)
              then do
                -- face-down phase
                if not (noMoreCards p)
                  then do
                    chosenFaceDown <- chooseFaceDownCard p
                    let remainingFaceDown = filter (/= chosenFaceDown) (faceDown p)
                        playerAfterRemoval = p { faceDown = remainingFaceDown }
                    replacePlayer playerAfterRemoval
                    if legalPlay topCard chosenFaceDown
                      then do
                        -- legal face-down play
                        stFd <- get
                        let newDiscard = discardPile stFd ++ [chosenFaceDown]
                        modify (\st' -> st' { discardPile = newDiscard })
                        stFd2 <- get
                        when (noMoreCards playerAfterRemoval && null (drawPile stFd2)) $ do
                          modify (\st' -> st' { finishedOrder = finishedOrder st' ++ [pId playerAfterRemoval] })
                          let updatedPlayer = playerAfterRemoval { finished = True }
                          replacePlayer updatedPlayer
                      else do
                        -- illegal face-down play: add card then pick up pile
                        stFd <- get
                        let newDiscard = discardPile stFd ++ [chosenFaceDown]
                        modify (\st' -> st' { discardPile = newDiscard, wasPilePickedUp = True })
                        giveWastePileTo playerAfterRemoval
                  else do
                    -- no cards anywhere, check drawPile to mark finished
                    stFd <- get
                    if null (drawPile stFd)
                      then do
                        modify (\st' -> st' { finishedOrder = finishedOrder st' ++ [pId p] })
                        let updatedPlayer = p { finished = True }
                        replacePlayer updatedPlayer
                      else return ()
              else do
                -- still have hand or face-up cards but no legal play -> pick up waste pile
                if null (hand p)
                  then do
                    discardFaceUp p
                    modify (\st' -> st' { wasPilePickedUp = True })
                    giveWastePileTo p
                  else do
                    modify (\st' -> st' { wasPilePickedUp = True })
                    giveWastePileTo p

        -- Replenish player's cards if they haven't finished
        stAfterTurn <- get
        let newPlayer = players stAfterTurn !! currentIx stAfterTurn
        unless (finished newPlayer) $
          replenishCards newPlayer

      -- 4. Move to next player
      advanceToNextPlayer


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
      let cardsToPlay = findFaceUpSets currentFaceUp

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



gameLoopWithHistory :: State GameState String

-- Why the discard pile was burned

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

          -- Advanced strategy (Not yet implemented)
            else
                return ""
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

  let (result, finalState) = runState (buildInitialState >> gameLoopWithHistory) initialState

  putStrLn result

playOneGame :: IO ()

--Bug: Doesnt reset wasPileBurned when using extensions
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

  let (result, finalState) = runState (buildInitialState >> gameLoop) initialState

  putStrLn result

--------------------------------------------------------------------------------
-- Step 4 
--------------------------------------------------------------------------------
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

  let (result, _) = runState (buildInitialState >> gameLoopWithHistory) initialState
  putStrLn result


--------------------------------------------------------------------------------
-- Step 5 — Smart Player and Tournaments
--------------------------------------------------------------------------------
--smartStrategy :: State GameState Deck

--playTournament :: Int -> IO [(String, Int)]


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
  if null deck then Nothing else Just (minimum deck)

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

-- Accepts the new player as a parameter
replacePlayer newPlayer = do
  currentState <- get
  let playerList = players currentState
  case findIndex (\p -> pId p == pId newPlayer) playerList of
    Just idx -> do
      let newPlayerList = take idx playerList ++ [newPlayer] ++ drop (idx + 1) playerList
      put currentState { players = newPlayerList }
    Nothing -> return ()

distributeCards :: Deck -> State GameState ()

-- May swap distribution order to make more sense, i.e faceDown first
-- Also, more typical distribution, as in give one card to one player, then the next, etc
-- This will work fine for now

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
    let filteredList = filter (== topCard) topCards
    return (length filteredList == 4)


buildInitialState :: State GameState ()

buildInitialState = do
  -- For three players
  let player1 = Player {pId = 1, pName = "Alice", hand = [], faceUp = [], faceDown = [], finished = False, strategy=1}
  let player2 = Player {pId = 2, pName = "Bob", hand = [], faceUp = [], faceDown = [], finished = False, strategy=1}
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


noMoreCards :: Player -> Bool

noMoreCards player
  | null (hand player) && null (faceUp player) && null (faceDown player) = True
  | otherwise = False

discardFaceUp :: Player -> State GameState ()

discardFaceUp player = do
  currentState <- get
  let faceUpCards = faceUp player
  let cardsToDiscard = findFaceUpSets faceUpCards

  modify (\s -> s {discardPile = discardPile currentState ++ cardsToDiscard})

findFaceUpSets :: Deck -> Deck

findFaceUpSets = findLargestSet

findLargestSet :: Deck -> Deck
findLargestSet [] = []
findLargestSet deck =
  let groups =
        groupBy (\c1 c2 -> rank c1 == rank c2) $
        sortBy (comparing rank) deck

      sortedGroups =
        sortBy (comparing (Down . length) <> comparing (rank . head)) groups
  in
      head sortedGroups


countCard :: Card -> Deck -> Int
countCard _ [] = 0
countCard card deck = length (filter (== card) deck)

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
      let cardsToPlay = findFaceUpSets currentFaceUp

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

-- Takes the finishing order and composes a message of winning order
makeFinishingMessage :: [PlayerId] -> State GameState String

makeFinishingMessage [] = return ""

makeFinishingMessage (currentId:rest) = do
  currentState <- get
  let Just nextPlayer = find (\p -> pId p == currentId) (players currentState)
  let nextPlayerName = pName nextPlayer
  restOfMessage <- makeFinishingMessage rest
  return (nextPlayerName ++ ", " ++ restOfMessage)

findLosingPlayerName :: [Player] -> State GameState String

findLosingPlayerName [] = return ""

findLosingPlayerName (player:rest) = do
  currentState <- get
  if (pId player) `elem` (finishedOrder currentState)
    then findLosingPlayerName rest
    else return (pName player)

-- Finds the first card under an eight
topVisibleCard :: Pile -> Maybe Card
topVisibleCard pile =
  case dropWhile ((== R8) . rank) (reverse pile) of
    []    -> Nothing
    c : _ -> Just c

advanceToNextPlayer :: State GameState ()
advanceToNextPlayer = do
  st <- get
  let ps   = players st
      n    = length ps
      dir  = playDirection st
      cur  = currentIx st

      nextIndex i = (i + dir) `mod` n

      -- skip finished players
      go i =
        let p = ps !! i
        in if finished p then go (nextIndex i) else i

      newIx = go (nextIndex cur)

  modify (\s -> s { currentIx = newIx
                  , turnNumber = turnNumber s + 1
                  })
  
  -- Find the next active (non-finished) player index,
-- respecting current playDirection.
nextActivePlayerIndex :: State GameState (Maybe Int)
nextActivePlayerIndex = do
  st <- get
  let ps   = players st
      n    = length ps
      dir  = playDirection st
      cur  = currentIx st

      nextIndex i = (i + dir) `mod` n

      go count i
        | count >= n = Nothing   -- no active players
        | otherwise =
            let p = ps !! i
            in if finished p
                 then go (count + 1) (nextIndex i)
                 else Just i
  return (go 0 (nextIndex cur))


-- Steal one random card from the target player's hand into the current player's hand
stealRandomCardFrom :: Int -> State GameState ()
stealRandomCardFrom targetIx = do
  st <- get
  let ps         = players st
      curIx      = currentIx st
      currentPl  = ps !! curIx
      targetPl   = ps !! targetIx
      targetHand = hand targetPl

  if null targetHand
    then return ()
    else do
      let gen          = rng st
          (i, gen')    = randomR (0, length targetHand - 1) gen
          stolenCard   = targetHand !! i
          newTargetHand = take i targetHand ++ drop (i + 1) targetHand
          newCurHand    = hand currentPl ++ [stolenCard]

          updatedTarget = targetPl  { hand = newTargetHand }
          updatedCur    = currentPl { hand = newCurHand }

      put st { rng = gen' }
      replacePlayer updatedCur
      replacePlayer updatedTarget

