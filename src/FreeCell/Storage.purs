module FreeCell.Storage where

import Prelude

import Data.Argonaut.Core (stringify)
import Data.Argonaut.Decode (class DecodeJson, decodeJson, parseJson)
import Data.Argonaut.Encode (class EncodeJson, encodeJson)
import Data.Either (Either(..), hush)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Traversable (traverse)
import Effect (Effect)
import Effect.Exception (try)
import FreeCell.Codec (decodeMove, encodeMove)
import FreeCell.Deal (deal, maxDeal)
import FreeCell.History (History, replay, steps)
import FreeCell.Stats (Result)
import Web.HTML (window)
import Web.HTML.Window (localStorage)
import Web.Storage.Storage (getItem, setItem)

-- | A game in progress. `started` becomes true at the first move and stays so,
-- | even if that move is undone. `autoSolved` is true once Solve has made a move,
-- | which keeps the game out of the statistics.
type Game =
  { id :: String
  , deal :: Int
  , history :: History
  , started :: Boolean
  , elapsed :: Number
  , undos :: Int
  , hints :: Int
  , autoSolved :: Boolean
  }

type SavedGame =
  { id :: String
  , deal :: Int
  , steps :: Array (Array (Array Int))
  , started :: Boolean
  , elapsed :: Number
  , undos :: Int
  , hints :: Int
  , autoSolved :: Maybe Boolean -- missing from older saves
  }

toSaved :: Game -> SavedGame
toSaved g =
  { id: g.id
  , deal: g.deal
  , steps: map (map encodeMove) (steps g.history)
  , started: g.started
  , elapsed: g.elapsed
  , undos: g.undos
  , hints: g.hints
  , autoSolved: Just g.autoSolved
  }

-- | Rebuilds the board by replaying the saved moves, so a corrupt save is
-- | rejected rather than loaded.
fromSaved :: SavedGame -> Maybe Game
fromSaved s
  | s.deal < 1 || s.deal > maxDeal = Nothing
  | otherwise = do
      moves <- traverse (traverse decodeMove) s.steps
      history <- replay (deal s.deal) moves
      pure
        { id: s.id
        , deal: s.deal
        , history
        , started: s.started
        , elapsed: s.elapsed
        , undos: s.undos
        , hints: s.hints
        , autoSolved: fromMaybe false s.autoSolved
        }

loadGame :: Effect (Maybe Game)
loadGame = load "freecell.game" <#> (_ >>= fromSaved)

saveGame :: Game -> Effect Boolean
saveGame = save "freecell.game" <<< toSaved

loadLog :: Effect (Array Result)
loadLog = fromMaybe [] <$> load "freecell.log"

saveLog :: Array Result -> Effect Boolean
saveLog = save "freecell.log"

loadAuto :: Effect Boolean
loadAuto = fromMaybe true <$> load "freecell.autoplay"

saveAuto :: Boolean -> Effect Boolean
saveAuto = save "freecell.autoplay"

load :: forall a. DecodeJson a => String -> Effect (Maybe a)
load key = try (window >>= localStorage >>= getItem key) <#> case _ of
  Right (Just text) -> hush (parseJson text >>= decodeJson)
  _ -> Nothing

-- | False when the browser refuses, for example with storage blocked or full.
save :: forall a. EncodeJson a => String -> a -> Effect Boolean
save key value =
  try (window >>= localStorage >>= setItem key (stringify (encodeJson value))) <#> case _ of
    Right _ -> true
    Left _ -> false
