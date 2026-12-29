module FreeCell.History where

import Prelude

import Data.Array as A
import Data.Foldable (foldM)
import Data.List (List(..), (:))
import Data.List as L
import Data.Maybe (Maybe(..))
import FreeCell.Game (Board, Move, autoPlay, play)

-- | One undoable step: the player's move followed by any automatic ones.
type Step = Array Move

type Entry = { step :: Step, other :: Board }

-- | `past` entries hold the board before the step, `future` ones the board
-- | after it; both have the nearest step first.
type History = { past :: List Entry, present :: Board, future :: List Entry }

start :: Board -> History
start present = { past: Nil, present, future: Nil }

moveCount :: History -> Int
moveCount h = L.length h.past

-- | Make a move, clearing the redo stack. Nothing if the move is illegal.
advance :: Boolean -> Move -> History -> Maybe History
advance auto move h = play move h.present <#> \moved ->
  let
    result = if auto then autoPlay moved else { board: moved, moves: [] }
  in
    { past: { step: A.cons move result.moves, other: h.present } : h.past
    , present: result.board
    , future: Nil
    }

undo :: History -> Maybe History
undo h = case h.past of
  Nil -> Nothing
  { step, other } : past ->
    Just { past, present: other, future: { step, other: h.present } : h.future }

redo :: History -> Maybe History
redo h = case h.future of
  Nil -> Nothing
  { step, other } : future ->
    Just { past: { step, other: h.present } : h.past, present: other, future }

-- | Steps from the first to the most recent.
steps :: History -> Array Step
steps h = A.reverse (A.fromFoldable (h.past <#> _.step))

-- | Rebuild a history from saved steps, rejecting any illegal move.
replay :: Board -> Array Step -> Maybe History
replay board = foldM apply (start board)
  where
  apply h step = foldM (flip play) h.present step <#> \present ->
    { past: { step, other: h.present } : h.past, present, future: Nil }
