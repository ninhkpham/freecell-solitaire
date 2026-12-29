module UI.Keyboard (Command(..), command) where

import Prelude

import Data.Array as A
import Data.Maybe (Maybe(..))
import Data.String (toLower)
import FreeCell.Game (Pile(..))
import Web.UIEvent.KeyboardEvent (KeyboardEvent)
import Web.UIEvent.KeyboardEvent as KE

data Command
  = ChoosePile Pile
  | Undo
  | Redo
  | Hint
  | Solve
  | NewGame
  | Pause
  | Cancel
  | Help

command :: KeyboardEvent -> Maybe Command
command event = commandFor (toLower (KE.key event)) event

commandFor :: String -> KeyboardEvent -> Maybe Command
commandFor key event
  | KE.altKey event = Nothing
  | KE.ctrlKey event || KE.metaKey event = case key of
      "z" | KE.shiftKey event -> Just Redo
      "z" -> Just Undo
      "y" -> Just Redo
      _ -> Nothing
  | KE.repeat event = Nothing
  | Just i <- A.elemIndex key [ "1", "2", "3", "4", "5", "6", "7", "8" ] = Just (ChoosePile (Column i))
  -- Layouts such as Vietnamese and French type other characters on the number row.
  | Just i <- A.elemIndex (KE.code event) (append "Digit" <<< show <$> A.range 1 8) = Just (ChoosePile (Column i))
  | Just i <- A.elemIndex key [ "q", "w", "e", "r" ] = Just (ChoosePile (Cell i))
  | otherwise = case key of
      "f" -> Just (ChoosePile Foundation)
      "h" -> Just Hint
      "s" -> Just Solve
      "n" -> Just NewGame
      "f2" -> Just NewGame
      "p" -> Just Pause
      "escape" -> Just Cancel
      "?" -> Just Help
      _ -> Nothing
