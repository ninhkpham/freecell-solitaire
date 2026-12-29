module FreeCell.Deal (deal, shuffled, maxDeal) where

import Prelude

import Data.Array as A
import Data.Int.Bits (shr, (.&.))
import Data.Maybe (Maybe(..), fromMaybe)
import FreeCell.Card (Card(..))
import FreeCell.Game (Board)

maxDeal :: Int
maxDeal = 1000000

-- | Cards in dealing order, using the Microsoft C runtime's `rand`.
-- | seed * 214013 stays below 2^53, so Int multiplication is exact here.
shuffled :: Int -> Array Card
shuffled number = go number (A.range 0 51) []
  where
  go seed deck out = case A.length deck of
    0 -> out
    left ->
      let
        seed' = (seed * 214013 + 2531011) .&. 0x7fffffff
        j = (seed' `shr` 16) `mod` left
        card = fromMaybe 0 (A.index deck j)
        lastCard = fromMaybe 0 (A.last deck)
        deck' = case A.updateAt j lastCard deck of
          Just d -> A.dropEnd 1 d
          Nothing -> []
      in
        go seed' deck' (A.snoc out (Card card))

deal :: Int -> Board
deal number =
  { columns: A.range 0 7 <#> \c ->
      A.mapMaybe (\r -> A.index cards (r * 8 + c)) (A.range 0 6)
  , cells: A.replicate 4 Nothing
  , foundations: A.replicate 4 0
  }
  where
  cards = shuffled number
