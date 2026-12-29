module FreeCell.Stats where

import Prelude

import Data.Array as A
import Data.Foldable (any, foldl, minimum, sum)
import Data.Int (floor, round, toNumber)
import Data.Maybe (Maybe(..))

-- | One finished game. Times are in milliseconds.
type Result =
  { id :: String
  , deal :: Int
  , won :: Boolean
  , duration :: Number
  , moves :: Int
  , undos :: Int
  , hints :: Int
  , finishedAt :: Number
  }

type Stats =
  { wins :: Int
  , losses :: Int
  , winRate :: Int
  , streak :: Int
  , bestStreak :: Int
  , bestTime :: Maybe Number
  , averageTime :: Maybe Number
  }

-- | Append a result unless that game has already been counted.
record :: Result -> Array Result -> Array Result
record result log
  | any (\r -> r.id == result.id) log = log
  | otherwise = A.snoc log result

-- | Summarise a log ordered oldest first. Times cover won games only.
summarise :: Array Result -> Stats
summarise log =
  { wins
  , losses: played - wins
  , winRate: if played == 0 then 0 else round (100.0 * toNumber wins / toNumber played)
  , streak: streaks.current
  , bestStreak: streaks.best
  , bestTime: minimum times
  , averageTime: if wins == 0 then Nothing else Just (sum times / toNumber wins)
  }
  where
  played = A.length log
  times = _.duration <$> A.filter _.won log
  wins = A.length times
  streaks = foldl step { current: 0, best: 0 } log
  step s r =
    let current = if r.won then s.current + 1 else 0
    in { current, best: max s.best current }

-- | Whether the latest game beat an earlier best time or winning streak.
newRecords :: Array Result -> { time :: Boolean, streak :: Boolean }
newRecords log =
  { time: before.wins > 0 && after.bestTime < before.bestTime
  , streak: before.wins > 0 && after.bestStreak > before.bestStreak
  }
  where
  before = summarise (A.dropEnd 1 log)
  after = summarise log

formatTime :: Number -> String
formatTime ms =
  if hours > 0 then show hours <> ":" <> pad minutes <> ":" <> pad seconds
  else show minutes <> ":" <> pad seconds
  where
  total = floor (ms / 1000.0)
  hours = total / 3600
  minutes = (total `mod` 3600) / 60
  seconds = total `mod` 60
  pad n = if n < 10 then "0" <> show n else show n
