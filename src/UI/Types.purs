module UI.Types where

import Prelude

import Data.Argonaut.Core (Json)
import Data.Map (Map)
import Data.Maybe (Maybe)
import Data.Nullable (Nullable)
import FreeCell.Game (Board, Move, Pile, isWon)
import FreeCell.Stats (Result)
import FreeCell.Storage (Game)
import Web.UIEvent.KeyboardEvent (KeyboardEvent)
import Web.UIEvent.MouseEvent (MouseEvent)

data NewDeal = Random | Restart | Numbered Int

data Dialog
  = Confirm NewDeal
  | SelectGame
  | Statistics
  | HelpDialog
  | WonDialog
  | StuckDialog

type Selection = { from :: Pile, grabbed :: Int }

-- | A pointer press, which turns into a drag once it moves far enough.
-- | `movable` is false when the pressed card is not part of an ordered run.
type Press =
  { from :: Pile
  , grabbed :: Int
  , movable :: Boolean
  , startX :: Int
  , startY :: Int
  , dx :: Int
  , dy :: Int
  , dragging :: Boolean
  }

type State =
  { game :: Game
  , log :: Array Result
  , autoPlay :: Boolean
  , selection :: Maybe Selection
  , press :: Maybe Press
  , movedAt :: Number -- when the last move was made, to tell it from a double-click
  , hint :: Maybe Move
  , thinking :: Boolean
  , solving :: Boolean -- Solve is playing the game out, one move per tick
  , solution :: Map String Move -- the next winning move for each position on a solved line
  , message :: String
  , dialog :: Maybe Dialog
  , dealInput :: String
  , paused :: Boolean
  , hidden :: Boolean
  , lastTick :: Number
  }

data Action
  = Initialize
  | Tick
  | VisibilityChanged Boolean
  | KeyPressed KeyboardEvent
  | PressStart Pile Int MouseEvent
  | PressMove MouseEvent
  | PressEnd MouseEvent
  | PressCancel
  | SendAway Pile
  | UndoMove
  | RedoMove
  | AskHint
  | ToggleSolve
  | SolverReplied String (Nullable Json)
  | CelebrationOver
  | TogglePause
  | SetAutoPlay Boolean
  | RequestDeal NewDeal
  | StartDeal NewDeal
  | OpenDialog Dialog
  | CloseDialog
  | SetDealInput String
  | SubmitDealInput

present :: State -> Board
present state = state.game.history.present

won :: State -> Boolean
won = isWon <<< present
