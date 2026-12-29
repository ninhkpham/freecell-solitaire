module Test.Main where

import Prelude

import Data.Argonaut.Decode (decodeJson, parseJson)
import Data.Argonaut.Encode (toJsonString)
import Data.Array as A
import Data.Either (hush)
import Data.Foldable (foldM, for_, sum)
import Data.Maybe (Maybe(..), isJust, isNothing, maybe)
import Data.String.CodeUnits (dropRight)
import Effect (Effect)
import Effect.Console (log)
import Effect.Exception (throw)
import FreeCell.Card (Card, cardName, mkCard)
import FreeCell.Codec (decodeBoard, decodeOutcome, encodeBoard, encodeOutcome)
import FreeCell.Deal (deal, shuffled)
import FreeCell.Game (Board, Pile(..), autoPlay, isLegal, isStuck, isWon, legalMoves, moveLimit, play, resolveMove)
import FreeCell.History as History
import FreeCell.Solver (Outcome(..), solve)
import FreeCell.Stats (Result, formatTime, newRecords, record, summarise)
import FreeCell.Storage (fromSaved, toSaved)

check :: String -> Boolean -> Effect Unit
check name ok = if ok then log ("ok   " <> name) else throw ("FAILED: " <> name)

-- Suits
clubs = 0 :: Int
diamonds = 1 :: Int
hearts = 2 :: Int
spades = 3 :: Int

empty :: Board
empty = { columns: A.replicate 8 [], cells: A.replicate 4 Nothing, foundations: A.replicate 4 0 }

withColumns :: Array (Array Card) -> Board
withColumns cols = empty { columns = cols <> A.replicate (8 - A.length cols) [] }

names :: Array Card -> Array String
names = map (dropRight 1 <<< cardName)

main :: Effect Unit
main = do
  check "deal 1 matches Windows" $ names (A.take 16 (shuffled 1)) ==
    [ "J♦", "2♦", "9♥", "J♣", "5♦", "7♥", "7♣", "5♥", "K♦", "K♣", "9♠", "5♠", "A♦", "Q♣", "K♥", "3♥" ]
  check "deal 617 matches Windows" $ names (A.take 8 (shuffled 617)) ==
    [ "7♦", "A♦", "5♣", "3♠", "5♠", "8♣", "2♦", "A♥" ]
  check "deals use every card once" $ A.length (A.nub (shuffled 1000000)) == 52
  check "columns hold 7 or 6 cards" $ map A.length (deal 1).columns == [ 7, 7, 7, 7, 6, 6, 6, 6 ]

  let
    run = [ mkCard 9 spades, mkCard 8 hearts, mkCard 7 clubs, mkCard 6 diamonds ]
    filler = [ mkCard 13 spades ]
    full = empty { cells = map (Just <<< mkCard 13) [ clubs, diamonds, hearts, spades ] }
    twoFree = empty { cells = [ Just (mkCard 13 clubs), Just (mkCard 13 hearts), Nothing, Nothing ] }
  check "limit: no space moves one card" $
    moveLimit false (full { columns = A.replicate 8 filler }) == 1
  check "limit: (cells + 1) * 2 ^ columns" $
    moveLimit false (twoFree { columns = [ [], [] ] <> A.replicate 6 filler }) == 12
  check "limit: an empty destination doesn't count" $
    moveLimit true (twoFree { columns = [ [], [] ] <> A.replicate 6 filler }) == 6

  let
    b = withColumns [ run, [ mkCard 9 clubs ], [ mkCard 9 diamonds ] ]
  check "a run moves by as much as fits" $
    resolveMove b { from: Column 0, grabbed: 4 } (Column 1) == Just { from: Column 0, to: Column 1, count: 3 }
  check "same colour is refused" $ isNothing (resolveMove b { from: Column 0, grabbed: 4 } (Column 2))
  check "an empty column takes the grabbed cards" $
    resolveMove b { from: Column 0, grabbed: 2 } (Column 5) == Just { from: Column 0, to: Column 5, count: 2 }
  check "too many cards are refused" $
    not isLegal (full { columns = [ run, [ mkCard 10 hearts ] ] <> A.replicate 6 filler })
      { from: Column 0, to: Column 1, count: 4 }
  check "foundations start at the ace" $
    isNothing (play { from: Column 0, to: Foundation, count: 1 } b)

  let
    auto = autoPlay (withColumns [ [ mkCard 3 clubs, mkCard 2 clubs, mkCard 1 clubs ] ])
  check "automatic play keeps a card others may need" $ auto.board.foundations == [ 2, 0, 0, 0 ]

  let
    h0 = History.start (deal 1)
    walk = foldM (\h _ -> A.head (legalMoves h.present) >>= \m -> History.advance true m h) h0 (A.range 1 8)
    rewind h = maybe h rewind (History.undo h)
    forward h = maybe h forward (History.redo h)
  check "undo and redo are exact" $
    (walk <#> rewind >>> _.present) == Just (deal 1)
      && (walk <#> rewind >>> forward >>> _.present) == (walk <#> _.present)

  let
    game = walk <#> { id: "x", deal: 1, history: _, started: true, elapsed: 1234.5, undos: 1, hints: 2, autoSolved: true }
    reloaded = game >>= \g -> hush (parseJson (toJsonString (toSaved g)) >>= decodeJson) >>= fromSaved
  check "saved games restore with their undo history" $
    isJust game && (reloaded <#> _.history) == (game <#> _.history)
  check "saved games remember that Solve was used" $ (reloaded <#> _.autoSolved) == Just true
  check "saves from before Solve still load" $
    ( hush (parseJson """{"id":"x","deal":1,"steps":[],"started":true,"elapsed":5,"undos":0,"hints":0}""" >>= decodeJson)
        >>= fromSaved <#> _.autoSolved
    ) == Just false
  check "saves with illegal moves are rejected" $
    isNothing (game <#> toSaved >>= \s -> fromSaved (s { steps = [ [ [ 0, 12, 1 ] ] ] }))
  check "boards survive the trip to the worker" $
    (walk >>= \h -> decodeBoard (encodeBoard h.present)) == (walk <#> _.present)

  let
    result :: String -> Boolean -> Number -> Result
    result id won duration = { id, deal: 1, won, duration, moves: 1, undos: 0, hints: 0, finishedAt: 0.0 }
    log' = [ result "a" true 60000.0, result "b" true 30000.0, result "c" false 5000.0, result "d" true 90000.0 ]
    stats = summarise log'
  check "statistics" $ stats ==
    { wins: 3, losses: 1, winRate: 75, streak: 1, bestStreak: 2, bestTime: Just 30000.0, averageTime: Just 60000.0 }
  check "a first win sets no records" $ newRecords (A.take 1 log') == { time: false, streak: false }
  check "a faster second win sets both" $ newRecords (A.take 2 log') == { time: true, streak: true }
  check "a slow win after a loss sets none" $ newRecords log' == { time: false, streak: false }
  check "a game is counted once" $ A.length (record (result "a" false 1.0) log') == 4
  check "times" $ map formatTime [ 0.0, 59999.0, 61000.0, 3661000.0 ] == [ "0:00", "0:59", "1:01", "1:01:01" ]

  let
    -- Every ace and two is buried, nothing stacks, and all cells are taken.
    stuck = full
      { columns = map (\s -> [ mkCard 1 s, mkCard 10 s ]) [ clubs, diamonds, hearts, spades ]
          <> map (\s -> [ mkCard 2 s, mkCard 8 s ]) [ clubs, diamonds, hearts, spades ]
      }
  check "a blocked position is stuck and unwinnable" $ isStuck stuck && case solve 100 stuck of
    Unwinnable -> true
    _ -> false

  solved <- pure $ A.range 1 200 <#> \n -> case (decodeOutcome (encodeOutcome (solve 100000 (deal n)))) of
    Just (Solved moves) -> case foldM (flip play) (deal n) moves of
      Just final | isWon final -> 1
      _ -> -1000
    _ -> 0
  for_ [ sum solved ] \n -> log ("     solved " <> show n <> " of 200 deals")
  check "solutions replay to a win" $ sum solved >= 190
