module UI.Dialogs (dialogView) where

import Prelude

import Data.Array as A
import Data.Maybe (Maybe(..), maybe)
import FreeCell.Deal (maxDeal)
import FreeCell.History (moveCount)
import FreeCell.Stats (formatTime, newRecords, summarise)
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import UI.Browser (formatDate)
import UI.Types (Action(..), Dialog(..), NewDeal(..), State)
import Web.Event.Event (EventType(..))
import Web.UIEvent.KeyboardEvent as KE

dialogView :: forall w. State -> Dialog -> HH.HTML w Action
dialogView state = case _ of
  Confirm next -> frame "Leave this game?"
    [ HH.p_
        [ HH.text
            if state.game.autoSolved then "You used Solve, so it won't count in your statistics."
            else "It will count as a loss."
        ]
    , buttons [ primary "Keep playing" CloseDialog, button "Leave game" (StartDeal next) ]
    ]
  SelectGame -> frame "Select game"
    [ HH.label [ HP.for "deal-number" ] [ HH.text ("Game number, 1 to " <> show maxDeal) ]
    , HH.input
        [ HP.id "deal-number"
        , HP.attr (HH.AttrName "inputmode") "numeric"
        , HP.attr (HH.AttrName "autocomplete") "off"
        , HP.value state.dealInput
        , HE.onValueInput SetDealInput
        , HE.handler' (EventType "keydown") \event -> do
            key <- KE.key <$> KE.fromEvent event
            if key == "Enter" then Just SubmitDealInput else Nothing
        ]
    , buttons [ primary "Play" SubmitDealInput, button "Cancel" CloseDialog ]
    ]
  Statistics -> frame "Statistics" (statistics <> [ buttons [ primary "Close" CloseDialog ] ])
  HelpDialog -> frame "How to play" (help <> [ buttons [ primary "Close" CloseDialog ] ])
  WonDialog | state.game.autoSolved -> frame "Solved"
    [ HH.p_
        [ HH.text $ "Game #" <> show state.game.deal <> " was finished with Solve, so it doesn't count in your statistics." ]
    , buttons
        [ primary "New game" (StartDeal Random)
        , button "Play it yourself" (StartDeal Restart)
        ]
    ]
  WonDialog -> frame "You won"
    [ HH.p_
        [ HH.text $ "Game #" <> show state.game.deal <> " in " <> formatTime state.game.elapsed
            <> " and "
            <> show (moveCount state.game.history)
            <> " moves."
        ]
    , if records.time then HH.p_ [ HH.text "That's your new best time!" ] else HH.text ""
    , if records.streak then HH.p_ [ HH.text $ "That's your longest winning streak: " <> show stats.bestStreak <> " games." ] else HH.text ""
    , buttons
        [ primary "New game" (StartDeal Random)
        , button "Play it again" (StartDeal Restart)
        , button "Statistics" (OpenDialog Statistics)
        ]
    ]
  StuckDialog -> frame "No more moves"
    [ HH.p_ [ HH.text "Undo to try another line, or start again." ]
    , buttons
        [ primary "Undo" UndoMove
        , button "Restart" (StartDeal Restart)
        , button "New game" (StartDeal Random)
        ]
    ]
  where
  frame title body = HH.div [ cls "overlay" ]
    [ HH.div
        [ cls "dialog"
        , HP.attr (HH.AttrName "role") "dialog"
        , HP.attr (HH.AttrName "aria-modal") "true"
        , HP.attr (HH.AttrName "aria-label") title
        ]
        ([ HH.h2_ [ HH.text title ] ] <> body)
    ]

  buttons = HH.div [ cls "buttons" ]
  button = buttonWith ""
  primary = buttonWith "primary"
  buttonWith c label action = HH.button
    [ cls c, HP.type_ HP.ButtonButton, HE.onClick (const action) ]
    [ HH.text label ]

  stats = summarise state.log
  records = newRecords state.log
  statistics =
    [ HH.dl [ cls "stats" ]
        [ stat "Won" (show stats.wins)
        , stat "Lost" (show stats.losses)
        , stat "Win rate" (if A.null state.log then "–" else show stats.winRate <> "%")
        , stat "Win streak" (show stats.streak)
        , stat "Best streak" (show stats.bestStreak)
        , stat "Best time" (time stats.bestTime)
        , stat "Average win" (time stats.averageTime)
        ]
    , if A.null state.log then HH.p_ [ HH.text "Finished games will be listed here." ]
      else HH.div [ cls "log" ]
        [ HH.table_
            [ HH.thead_ [ HH.tr_ (heading <$> [ "Game", "Result", "Time", "Moves", "Undos", "Hints", "Finished" ]) ]
            , HH.tbody_ (row <$> A.take 200 (A.reverse state.log))
            ]
        ]
    ]
  time = maybe "–" formatTime
  stat label value = HH.div_ [ HH.dt_ [ HH.text label ], HH.dd_ [ HH.text value ] ]
  heading label = HH.th [ HP.attr (HH.AttrName "scope") "col" ] [ HH.text label ]
  row r = HH.tr_ $ (\text -> HH.td_ [ HH.text text ]) <$>
    [ "#" <> show r.deal
    , if r.won then "Won" else "Lost"
    , formatTime r.duration
    , show r.moves
    , show r.undos
    , show r.hints
    , formatDate r.finishedAt
    ]

  help =
    [ HH.p_ [ HH.text "Build each suit from ace to king on the four piles at the top right. In the columns, place cards in descending order with alternating colours. Each free cell at the top left holds one card." ]
    , HH.p_ [ HH.text "Click a card and then its destination, or drag it. Double-click sends a card to its foundation, or else to a free cell." ]
    , HH.table [ cls "keys" ]
        [ HH.tbody_ $ keyRow <$>
            [ { keys: "1–8", does: "Select a column, then another to move there" }
            , { keys: "Same number twice", does: "Move the top card to a free cell" }
            , { keys: "Q W E R", does: "Select or move to a free cell" }
            , { keys: "F", does: "Move the selected card to its foundation" }
            , { keys: "H", does: "Hint" }
            , { keys: "S", does: "Solve: play the game out for you, or stop" }
            , { keys: "Ctrl/⌘ Z, Ctrl/⌘ Y", does: "Undo, redo" }
            , { keys: "N or F2", does: "New game" }
            , { keys: "P", does: "Pause" }
            , { keys: "Esc", does: "Cancel the selection" }
            ]
        ]
    , HH.p_ [ HH.text "Leaving a game after your first move counts as a loss. Closing the page does not: the game will be waiting when you return. Once Solve makes a move, the game counts as neither a win nor a loss." ]
    ]
  keyRow k = HH.tr_
    [ HH.th [ HP.attr (HH.AttrName "scope") "row" ] [ HH.text k.keys ], HH.td_ [ HH.text k.does ] ]

  cls :: forall r i. String -> HP.IProp (class :: String | r) i
  cls = HP.class_ <<< HH.ClassName
