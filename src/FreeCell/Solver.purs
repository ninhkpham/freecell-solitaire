module FreeCell.Solver (Outcome(..), solve, boardKey) where

import Prelude

import Data.Array as A
import Data.Foldable (foldl, sum)
import Data.List (List(..), (:))
import Data.Map (Map)
import Data.Map as M
import Data.Maybe (Maybe(..), maybe)
import Data.Set as S
import Data.String (joinWith)
import Data.String.CodeUnits (fromCharArray)
import Data.Char (fromCharCode)
import FreeCell.Card (Card, cardId, rank, stacksOn, suit)
import FreeCell.Game (Board, Move, applyMove, foundation, isWon, legalMoves, safeMove)

data Outcome
  = Solved (Array Move)
  -- | Every reachable position was searched without finding a win.
  | Unwinnable
  -- | Out of budget; the moves lead to the most promising position seen.
  | GaveUp (Array Move)

type Node = { board :: Board, path :: List Move, depth :: Int }

type Search =
  { queue :: Map Int (List Node)
  , seen :: S.Set String
  , best :: { score :: Int, path :: List Move }
  }

-- | Greedy best-first search, visiting at most `budget` positions.
solve :: Int -> Board -> Outcome
solve budget start
  | isWon start = Solved []
  | otherwise = go budget
      { queue: M.singleton 0 (pure { board: start, path: Nil, depth: 0 })
      , seen: S.singleton (canonicalKey start)
      , best: { score: top, path: Nil }
      }
  where
  go n search = case M.findMin search.queue of
    Nothing -> Unwinnable
    Just { key, value } -> case value of
      Nil -> go n search { queue = M.delete key search.queue }
      node : rest
        | isWon node.board -> Solved (unwind node.path)
        | n <= 0 -> GaveUp (unwind search.best.path)
        | otherwise ->
            let
              queue = if isNil rest then M.delete key search.queue else M.insert key rest search.queue
            in
              go (n - 1) (foldl (visit node) search { queue = queue } (successors node.board))

  visit node search move =
    let
      board = applyMove move node.board
      key = canonicalKey board
    in
      if S.member key search.seen then search
      else
        let
          next = { board, path: move : node.path, depth: node.depth + 1 }
          cost = estimate board
          score = cost * 4 + next.depth
        in
          { queue: M.alter (Just <<< maybe (pure next) (next : _)) score search.queue
          , seen: S.insert key search.seen
          , best: if cost < search.best.score then { score: cost, path: next.path } else search.best
          }

  isNil = case _ of
    Nil -> true
    _ -> false

  unwind = A.reverse <<< A.fromFoldable

-- | Safe foundation moves never cost anything, so take them unconditionally.
successors :: Board -> Array Move
successors board = maybe (legalMoves board) A.singleton (safeMove board)

-- | Lower is closer to a win: counts cards left to play, cards in the way of
-- | lower ones, breaks in sequence, how deep the next needed cards are buried,
-- | and how little free space remains.
estimate :: Board -> Int
estimate board =
  4 * (52 - sum board.foundations) + sum (columnCost <$> board.columns) + space
  where
  occupied = foldl (\n c -> if c == Nothing then n else n + 1) 0 board.cells
  empties = foldl (\n c -> if A.null c then n + 1 else n) 0 board.columns
  space = case 4 - occupied + empties of
    0 -> 12
    1 -> 5
    2 -> 2
    _ -> 0

  columnCost cards = (foldl step { cost: 0, lowest: 99, prev: Nothing, index: 0 } cards).cost
    where
    size = A.length cards
    step acc card =
      let
        r = rank card
        blocking = if r > acc.lowest then 2 else 0
        broken = case acc.prev of
          Just p | not (stacksOn card p) -> 1
          _ -> 0
        buried = if foundation (suit card) board + 1 == r then 2 * (size - 1 - acc.index) else 0
      in
        { cost: acc.cost + blocking + broken + buried
        , lowest: min r acc.lowest
        , prev: Just card
        , index: acc.index + 1
        }

-- | Identifies a position exactly, including which column is which.
boardKey :: Board -> String
boardKey board = joinWith "|" (map cardsKey board.columns <> [ cellsKey board.cells ])

-- | Identifies a position up to reordering columns and cells. Foundations are
-- | implied by the cards that remain.
canonicalKey :: Board -> String
canonicalKey board =
  joinWith "|" (A.sort (map cardsKey board.columns) <> [ cardsKey (A.sort (A.catMaybes board.cells)) ])

cellsKey :: Array (Maybe Card) -> String
cellsKey = fromCharArray <<< map (maybe '.' cardChar)

cardsKey :: Array Card -> String
cardsKey = fromCharArray <<< map cardChar

cardChar :: Card -> Char
cardChar card = maybe '?' identity (fromCharCode (cardId card + 65))
