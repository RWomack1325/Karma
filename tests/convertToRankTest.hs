module ConvertToRankTest where
    data Suit = Clubs | Diamonds | Hearts | Spades
      deriving (Eq, Ord, Enum, Bounded, Show, Read)

    data Rank = R2 | R3 | R4 | R5 | R6 | R7 | R8 | R9 | R10 | RJ | RQ | RK | RA
      deriving (Eq, Ord, Enum, Bounded, Show, Read)

    data Card = Card { rank :: Rank, suit :: Suit }
      deriving (Eq, Show, Read)

    type Deck = [Card]
    type Pile = [Card]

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

    convertToRank :: Deck -> [Rank]

    convertToRank [] = []
    convertToRank [card] = [rank card]

    convertToRank (card:xs) =
      rank card : convertToRank xs

    
    testConvertToRank :: IO ()
    testConvertToRank = do
        print $ convertToRank []   
        print $ convertToRank testDeck1   
        print $ convertToRank testDeck2
        print $ convertToRank testDeck3