-- | JSON forms of moves, boards and solver replies, shared by saved games and
-- | the messages exchanged with the solver worker.
module FreeCell.Codec where

import Prelude

import Data.Argonaut.Core (Json)
import Data.Argonaut.Decode (decodeJson)
import Data.Argonaut.Encode (encodeJson)
import Data.Either (hush)
import Data.Maybe (Maybe(..), maybe)
import Data.Traversable (traverse)
import FreeCell.Card (Card(..), cardId)
import FreeCell.Game (Board, Move, Pile(..))
import FreeCell.Solver (Outcome(..))

pileCode :: Pile -> Int
pileCode = case _ of
  Column i -> i
  Cell i -> 8 + i
  Foundation -> 12

pileFromCode :: Int -> Maybe Pile
pileFromCode n
  | n >= 0 && n < 8 = Just (Column n)
  | n >= 8 && n < 12 = Just (Cell (n - 8))
  | n == 12 = Just Foundation
  | otherwise = Nothing

encodeMove :: Move -> Array Int
encodeMove m = [ pileCode m.from, pileCode m.to, m.count ]

decodeMove :: Array Int -> Maybe Move
decodeMove = case _ of
  [ f, t, count ] -> { from: _, to: _, count } <$> pileFromCode f <*> pileFromCode t
  _ -> Nothing

encodeBoard :: Board -> Json
encodeBoard board = encodeJson
  { columns: map (map cardId) board.columns
  , cells: map (maybe (-1) cardId) board.cells
  , foundations: board.foundations
  }

decodeBoard :: Json -> Maybe Board
decodeBoard json = hush (decodeJson json) <#>
  \(raw :: { columns :: Array (Array Int), cells :: Array Int, foundations :: Array Int }) ->
    { columns: map (map Card) raw.columns
    , cells: raw.cells <#> \c -> if c < 0 then Nothing else Just (Card c)
    , foundations: raw.foundations
    }

encodeOutcome :: Outcome -> Json
encodeOutcome = case _ of
  Solved moves -> encodeJson { kind: "solved", moves: map encodeMove moves }
  Unwinnable -> encodeJson { kind: "unwinnable", moves: [] :: Array (Array Int) }
  GaveUp moves -> encodeJson { kind: "gaveUp", moves: map encodeMove moves }

decodeOutcome :: Json -> Maybe Outcome
decodeOutcome json = do
  raw :: { kind :: String, moves :: Array (Array Int) } <- hush (decodeJson json)
  moves <- traverse decodeMove raw.moves
  case raw.kind of
    "solved" -> Just (Solved moves)
    "unwinnable" -> Just Unwinnable
    "gaveUp" -> Just (GaveUp moves)
    _ -> Nothing
