module FreeCell.Card where

import Prelude

import Data.Array (index)
import Data.Maybe (fromMaybe)

-- | A card is an index into the unshuffled deck, in the order used by the
-- | Microsoft deal algorithm: all four aces first, suits ordered C D H S.
newtype Card = Card Int

derive newtype instance Eq Card
derive newtype instance Ord Card
derive newtype instance Show Card

mkCard :: Int -> Int -> Card
mkCard r s = Card ((r - 1) * 4 + s)

cardId :: Card -> Int
cardId (Card c) = c

-- | 1 (ace) to 13 (king).
rank :: Card -> Int
rank (Card c) = c / 4 + 1

-- | 0 clubs, 1 diamonds, 2 hearts, 3 spades.
suit :: Card -> Int
suit (Card c) = c `mod` 4

isRed :: Card -> Boolean
isRed card = let s = suit card in s == 1 || s == 2

-- | Can `upper` be placed on `lower` in a column?
stacksOn :: Card -> Card -> Boolean
stacksOn upper lower = rank upper + 1 == rank lower && isRed upper /= isRed lower

rankLabel :: Card -> String
rankLabel card = fromMaybe "?" $ index
  [ "A", "2", "3", "4", "5", "6", "7", "8", "9", "10", "J", "Q", "K" ]
  (rank card - 1)

-- | The trailing variation selector asks for text rather than emoji glyphs.
suitSymbol :: Int -> String
suitSymbol s = fromMaybe "?" (index [ "♣", "♦", "♥", "♠" ] s) <> "\xFE0E"

suitName :: Int -> String
suitName s = fromMaybe "?" $ index [ "clubs", "diamonds", "hearts", "spades" ] s

cardName :: Card -> String
cardName card = rankLabel card <> suitSymbol (suit card)
