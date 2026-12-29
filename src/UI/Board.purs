module UI.Board (board) where

import Prelude

import Data.Array as A
import Data.Foldable (any)
import Data.Int (toNumber)
import Data.Maybe (Maybe(..), isNothing)
import Data.String.CodeUnits as CU
import Data.Tuple (Tuple(..))
import FreeCell.Card (Card, cardId, isRed, mkCard, rank, rankLabel, suit, suitName, suitSymbol)
import FreeCell.Codec (pileCode)
import FreeCell.Game (Pile(..), runLength)
import FreeCell.Game as Game
import Halogen.HTML as HH
import Halogen.HTML.Elements.Keyed as HK
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import UI.Types (Action(..), State, present)
import Web.Event.Event (EventType(..))
import Web.UIEvent.MouseEvent as ME

type Placed =
  { card :: Card
  , pile :: Pile
  , grabbed :: Int -- cards from this one to the end of the pile
  , movable :: Boolean
  , tight :: Boolean -- overlapped too closely to show a stacked index
  , x :: Number
  , y :: Number
  , z :: Int
  }

-- Lengths are in cqw: hundredths of the board's width.

slotX :: Int -> Number
slotX i = toNumber i * 12.5 + 0.75

columnTop :: Number
columnTop = 20.0

-- | Vertical distance between cards, squeezed so long columns still fit.
fan :: Int -> Number
fan n = if n <= 1 then 0.0 else min 4.0 (34.0 / toNumber (n - 1))

placeCards :: Game.Board -> Array Placed
placeCards b = columns <> cells <> foundations
  where
  columns = join $ A.mapWithIndex
    ( \i cards ->
        let
          n = A.length cards
          run = runLength cards
        in
          A.mapWithIndex
            ( \row card ->
                { card
                , pile: Column i
                , grabbed: n - row
                , movable: n - row <= run
                , tight: fan n < 3.9 && row < n - 1
                , x: slotX i
                , y: columnTop + toNumber row * fan n
                , z: row + 1
                }
            )
            cards
    )
    b.columns
  cells = join $ A.mapWithIndex
    ( \i held -> A.fromFoldable held <#> \card ->
        { card, pile: Cell i, grabbed: 1, movable: true, tight: false, x: slotX i, y: 1.0, z: 1 }
    )
    b.cells
  foundations = join $ A.mapWithIndex
    ( \s top -> (if top == 0 then [] else A.range 1 top) <#> \r ->
        { card: mkCard r s, pile: Foundation, grabbed: 0, movable: false, tight: false, x: slotX (4 + s), y: 1.0, z: r }
    )
    b.foundations

board :: forall w. State -> HH.HTML w Action
board state = HH.div
  [ HP.class_ (HH.ClassName "board"), HP.attr (HH.AttrName "aria-label") "FreeCell board" ]
  [ HH.div_ (cellSlots <> foundationSlots <> columnSlots)
  -- Cards keep a fixed order in the page so that only their positions change,
  -- which lets CSS animate every move.
  , HK.div_ (A.sortWith (cardId <<< _.card) (placeCards b) <#> \p -> Tuple (show (cardId p.card)) (cardView p))
  ]
  where
  b = present state

  slot pile x y label classes = HH.div
    [ HP.classes (map HH.ClassName ([ "slot" ] <> classes <> targetClass pile))
    , HP.attr (HH.AttrName "data-pile") (show (pileCode pile))
    , HP.style (position x y)
    , pointerDown (PressStart pile 0)
    ]
    [ HH.text label ]

  cellSlots = A.range 0 3 <#> \i -> slot (Cell i) (slotX i) 1.0 "" []
  foundationSlots = A.range 0 3 <#> \s ->
    slot Foundation (slotX (4 + s)) 1.0 (suitSymbol s) [ "home" ]
  columnSlots = (A.range 0 7 <#> \i -> slot (Column i) (slotX i) columnTop "" [ "tall" ])
    <> (A.range 0 7 <#> \i -> keyLabel i (show (i + 1)))
    <> (A.mapWithIndex (\i k -> cellLabel i k) [ "Q", "W", "E", "R" ])

  keyLabel i text = HH.span
    [ HP.class_ (HH.ClassName "key"), HP.style (position (slotX i) 17.1) ]
    [ HH.text text ]

  cellLabel i text =
    if isNothing (Game.cell i b) then HH.span
      [ HP.class_ (HH.ClassName "key cell-key"), HP.style (position (slotX i) 7.5) ]
      [ HH.text text ]
    else HH.text ""

  targetClass pile = case state.hint of
    Just h | h.to == pile -> [ "hint-target" ]
    _ -> []

  cardView p = HH.div
    [ HP.classes $ map HH.ClassName $
        [ "card", if isRed p.card then "red" else "black" ]
          <> (if p.tight then [ "tight" ] else [])
          <> (if selected p then [ "selected" ] else [])
          <> (if dragged p then [ "dragging" ] else [])
          <> (if hinted p then [ "hinted" ] else [])
          <> (if hintTarget p then [ "hint-target" ] else [])
    , HP.attr (HH.AttrName "data-pile") (show (pileCode p.pile))
    , HP.attr (HH.AttrName "role") "img"
    , HP.attr (HH.AttrName "aria-label") (rankLabel p.card <> " of " <> suitName (suit p.card))
    , HP.style (cardPosition p <> ";z-index:" <> show (if dragged p then 100 + p.z else p.z))
    , pointerDown (PressStart p.pile (if p.movable then p.grabbed else 0))
    , HE.handler' (EventType "dblclick") \_ -> case p.pile of
        Foundation -> Nothing
        _ -> Just (SendAway p.pile)
    ]
    [ HH.img [ HP.src (artwork p.card), HP.alt "", HP.attr (HH.AttrName "draggable") "false" ]
    , index "corner" p.card
    , index "corner opposite" p.card
    ]

  index classes card = HH.span [ HP.class_ (HH.ClassName classes) ]
    [ HH.span_ [ HH.text (rankLabel card) ], HH.span_ [ HH.text (suitSymbol (suit card)) ] ]

  selected p = any (\s -> s.from == p.pile && p.grabbed <= s.grabbed) state.selection
  hinted p = any (\h -> h.from == p.pile && p.grabbed <= h.count) state.hint
  hintTarget p = any (\h -> h.to == p.pile && isTop p) state.hint
  isTop p = case p.pile of
    Column _ -> p.grabbed == 1
    _ -> true
  dragged p = any (\d -> d.dragging && d.from == p.pile && p.grabbed <= d.grabbed) state.press

  -- Dragging changes left and top rather than adding a transform, so that a
  -- dropped card animates from where it was let go, not from where it started.
  cardPosition p = case state.press of
    Just d | dragged p -> "left:" <> shifted p.x d.dx <> ";top:" <> shifted p.y d.dy
    _ -> position p.x p.y
  shifted at by = "calc(" <> show at <> "cqw + " <> show by <> "px)"

  pointerDown toAction = HE.handler' (EventType "pointerdown") (map toAction <<< ME.fromEvent)

  position x y = "left:" <> show x <> "cqw;top:" <> show y <> "cqw"

artwork :: Card -> String
artwork card = "cards/" <> letter (rank card - 1) "A23456789TJQK" <> letter (suit card) "CDHS" <> ".svg"
  where
  letter i = CU.take 1 <<< CU.drop i
