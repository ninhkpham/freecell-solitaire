module UI.App (component) where

import Prelude

import Data.Array as A
import Data.DateTime.Instant (unInstant)
import Data.Foldable (foldl, for_, traverse_)
import Data.Int (floor, fromString)
import Data.Map as M
import Data.Maybe (Maybe(..), isJust, isNothing, maybe)
import Data.Newtype (unwrap)
import Data.Nullable (Nullable, toMaybe)
import Data.Argonaut.Core (Json)
import Data.String (joinWith, trim)
import Effect (Effect)
import Effect.Aff.Class (class MonadAff)
import Effect.Now (now)
import Effect.Random (randomInt)
import FreeCell.Card (cardName)
import FreeCell.Codec (decodeOutcome, encodeBoard, pileFromCode)
import FreeCell.Deal (deal, maxDeal)
import FreeCell.Game (Move, Pile(..), applyMove, column, firstEmptyCell, isStuck, legalMoves, resolveMove, runLength, topCard)
import FreeCell.History as History
import FreeCell.Solver (Outcome(..), boardKey)
import FreeCell.Stats (formatTime, record)
import FreeCell.Storage (Game)
import FreeCell.Storage as Storage
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import Halogen.Query.Event (eventListener)
import Halogen.Subscription as HS
import UI.Board (board)
import UI.Browser as Browser
import UI.Celebration (celebrate)
import UI.Dialogs (dialogView)
import UI.Keyboard as K
import UI.Types (Action(..), Dialog(..), NewDeal(..), State, present, won)
import Web.Event.Event (EventType(..), preventDefault, target)
import Web.HTML (window)
import Web.HTML.HTMLInputElement as Input
import Web.HTML.Window as Window
import Web.UIEvent.KeyboardEvent as KE
import Web.UIEvent.MouseEvent as ME

component :: forall q i o m. MonadAff m => H.Component q i o m
component = H.mkComponent
  { initialState: const initialState
  , render
  , eval: H.mkEval H.defaultEval { handleAction = handleAction, initialize = Just Initialize }
  }

initialState :: State
initialState =
  { game: newGame "" 1
  , log: []
  , autoPlay: true
  , selection: Nothing
  , press: Nothing
  , movedAt: 0.0
  , hint: Nothing
  , thinking: false
  , solving: false
  , solution: M.empty
  , message: ""
  , dialog: Nothing
  , dealInput: ""
  , paused: false
  , hidden: false
  , lastTick: 0.0
  }

newGame :: String -> Int -> Game
newGame id number =
  { id
  , deal: number
  , history: History.start (deal number)
  , started: false
  , elapsed: 0.0
  , undos: 0
  , hints: 0
  , autoSolved: false
  }

-- Rendering

render :: forall w. State -> HH.HTML w Action
render state = HH.div [ cls "app" ]
  [ HH.div ([ cls "table" ] <> inert)
      [ HH.header_
          [ HH.div [ cls "status" ]
              [ HH.h1_ [ HH.text ("FreeCell #" <> show state.game.deal) ]
              , HH.span [ cls "timer", HP.attr (HH.AttrName "aria-label") "Time" ]
                  [ HH.text (formatTime state.game.elapsed) ]
              , HH.span_ [ HH.text (plural (History.moveCount state.game.history) "move") ]
              ]
          , HH.div [ cls "toolbar" ]
              [ button "New" (RequestDeal Random) true
              , button "Select" (OpenDialog SelectGame) true
              , button "Restart" (RequestDeal Restart) state.game.started
              , button "Undo" UndoMove (canPlay && not (A.null (History.steps state.game.history)))
              , button "Redo" RedoMove (canPlay && isJust (History.redo state.game.history))
              , button "Hint" AskHint (canPlay && not state.thinking)
              , button (if state.solving then "Stop" else "Solve") ToggleSolve canPlay
              , button (if state.paused then "Resume" else "Pause") TogglePause (state.game.started && not (won state))
              , button "Statistics" (OpenDialog Statistics) true
              , button "Help" (OpenDialog HelpDialog) true
              ]
          ]
      , HH.div [ cls "board-frame" ]
          [ if state.paused then HH.button
              [ cls "paused", HE.onClick (const TogglePause) ]
              [ HH.text "Paused. Click to resume." ]
            else board state
          ]
      , HH.footer_
          [ HH.p [ cls "message", HP.attr (HH.AttrName "role") "status" ] [ HH.text state.message ]
          , HH.label_
              [ HH.input [ HP.type_ HP.InputCheckbox, HP.checked state.autoPlay, HE.onChecked SetAutoPlay ]
              , HH.text "Play safe cards to the foundations"
              ]
          ]
      ]
  , maybe (HH.text "") (dialogView state) state.dialog
  ]
  where
  canPlay = not state.paused && not (won state)
  inert = if isJust state.dialog then [ HP.attr (HH.AttrName "inert") "" ] else []
  cls :: forall r i. String -> HP.IProp (class :: String | r) i
  cls = HP.class_ <<< HH.ClassName
  button label action enabled = HH.button
    [ HP.type_ HP.ButtonButton, HP.disabled (not enabled), HE.onClick (const action) ]
    [ HH.text label ]

plural :: Int -> String -> String
plural n noun = show n <> " " <> noun <> if n == 1 then "" else "s"

-- Behaviour

type App o m a = H.HalogenM State Action () o m a

handleAction :: forall o m. MonadAff m => Action -> App o m Unit
handleAction = case _ of
  Initialize -> do
    log <- H.liftEffect Storage.loadLog
    auto <- H.liftEffect Storage.loadAuto
    time <- H.liftEffect currentTime
    H.modify_ _ { log = log, autoPlay = auto, lastTick = time }
    saved <- H.liftEffect Storage.loadGame
    case saved of
      Just game -> do
        H.modify_ _ { game = game }
        finished <- H.gets won
        if finished then startDeal Random else announceIfStuck
      Nothing -> startDeal Random
    ticks <- H.liftEffect HS.create
    void $ H.subscribe ticks.emitter
    H.liftEffect do
      Browser.every 250 (HS.notify ticks.listener Tick)
      Browser.onVisibility (HS.notify ticks.listener <<< VisibilityChanged)
    win <- H.liftEffect window
    let
      listen name toAction = void $ H.subscribe $
        eventListener (EventType name) (Window.toEventTarget win) toAction
    listen "keydown" (map KeyPressed <<< KE.fromEvent)
    listen "pointermove" (map PressMove <<< ME.fromEvent)
    listen "pointerup" (map PressEnd <<< ME.fromEvent)
    listen "pointercancel" (const (Just PressCancel))

  Tick -> do
    solveStep
    before <- H.gets _.game.elapsed
    accrueTime
    after <- H.gets _.game.elapsed
    -- Keep the saved clock within a few seconds of the real one.
    when (fiveSeconds after /= fiveSeconds before) saveGame

  VisibilityChanged hidden -> do
    accrueTime
    H.modify_ _ { hidden = hidden }
    when hidden saveGame

  KeyPressed event -> for_ (K.command event) \command -> do
    state <- H.get
    let
      inTextField = case target (KE.toEvent event) >>= Input.fromEventTarget of
        Just _ -> isJust state.dialog
        Nothing -> false
    case command of
      K.Cancel -> cancel
      _ | isJust state.dialog || inTextField -> pure unit
      _ -> do
        H.liftEffect (preventDefault (KE.toEvent event))
        case command of
          K.ChoosePile pile -> playing (choosePile pile)
          K.Undo -> handleAction UndoMove
          K.Redo -> handleAction RedoMove
          K.Hint -> handleAction AskHint
          K.Solve -> handleAction ToggleSolve
          K.NewGame -> handleAction (RequestDeal Random)
          K.Pause -> handleAction TogglePause
          K.Help -> handleAction (OpenDialog HelpDialog)
          K.Cancel -> pure unit

  PressStart from grabbed event -> playing $ when (ME.button event == 0) do
    H.modify_ _
      { press = Just
          { from
          , grabbed
          , movable: grabbed > 0
          , startX: ME.clientX event
          , startY: ME.clientY event
          , dx: 0
          , dy: 0
          , dragging: false
          }
      }

  PressMove event -> do
    press <- H.gets _.press
    for_ press \p -> do
      let
        dx = ME.clientX event - p.startX
        dy = ME.clientY event - p.startY
        dragging = p.dragging || (p.movable && dx * dx + dy * dy > 36)
      when dragging $ H.modify_ _
        { press = Just p { dx = dx, dy = dy, dragging = true }, selection = Nothing }

  PressEnd event -> do
    press <- H.gets _.press
    for_ press \p -> do
      dropped <- H.liftEffect (Browser.pileAt (ME.clientX event) (ME.clientY event))
      H.modify_ _ { press = Nothing }
      playing
        if p.dragging then
          for_ (toMaybe dropped >>= pileFromCode) \to ->
            when (to /= p.from) do
              moved <- tryMove { from: p.from, grabbed: p.grabbed } to
              unless moved (say "That move isn't allowed.")
        else tap p.from p.grabbed

  PressCancel -> H.modify_ _ { press = Nothing }

  SendAway pile -> playing do
    state <- H.get
    time <- H.liftEffect currentTime
    -- A quick second click on a move's destination is not a double-click.
    when (time - state.movedAt > 500.0) do
      home <- tryMove { from: pile, grabbed: 1 } Foundation
      case pile of
        Column _ | not home -> toFreeCell pile
        _ -> pure unit

  UndoMove -> do
    stopSolving
    state <- H.get
    unless (state.paused || won state) $ for_ (History.undo state.game.history) \history -> do
      changeBoard _ { history = history, undos = state.game.undos + 1 }
      H.modify_ _ { dialog = Nothing }

  RedoMove -> playing do
    history <- H.gets _.game.history
    for_ (History.redo history) \next -> do
      changeBoard _ { history = next }
      settle

  AskHint -> playing do
    state <- H.get
    unless state.thinking do
      H.modify_ _ { selection = Nothing }
      let key = boardKey (present state)
      case M.lookup key state.solution of
        Just move -> showHint "Hint" move
        Nothing -> findSolution

  ToggleSolve -> do
    solving <- H.gets _.solving
    if solving then stopSolving
    else playing $ H.modify_ _
      { solving = true, selection = Nothing, press = Nothing, hint = Nothing, message = searching }

  SolverReplied key reply -> do
    state <- H.get
    when (state.thinking && key == boardKey (present state)) do
      H.modify_ _ { thinking = false }
      showOutcome reply

  CelebrationOver -> openDialog WonDialog

  TogglePause -> do
    state <- H.get
    when (state.game.started && not (won state)) do
      accrueTime
      stopSolving
      stopThinking
      H.modify_ _ { paused = not state.paused, selection = Nothing, press = Nothing, message = "" }

  SetAutoPlay auto -> do
    H.modify_ _ { autoPlay = auto }
    void $ H.liftEffect (Storage.saveAuto auto)

  RequestDeal next -> do
    state <- H.get
    if state.game.started && not (won state) then openDialog (Confirm next)
    else startDeal next

  StartDeal next -> startDeal next

  OpenDialog dialog -> openDialog dialog

  CloseDialog -> cancel

  SetDealInput text -> H.modify_ _ { dealInput = text }

  SubmitDealInput -> do
    text <- H.gets _.dealInput
    case fromString (trim text) of
      Just n | n >= 1 && n <= maxDeal -> do
        H.modify_ _ { dialog = Nothing }
        handleAction (RequestDeal (Numbered n))
      _ -> H.liftEffect (Browser.focusFirst "#deal-number")

fiveSeconds :: Number -> Int
fiveSeconds ms = floor (ms / 5000.0)

currentTime :: Effect Number
currentTime = unwrap <<< unInstant <$> now

say :: forall o m. String -> App o m Unit
say message = H.modify_ _ { message = message }

searching :: String
searching = "Looking for a winning line…"

-- | Run a player's action, only while the board accepts moves. It takes over
-- | from Solve.
playing :: forall o m. MonadAff m => App o m Unit -> App o m Unit
playing action = do
  state <- H.get
  unless (state.paused || isJust state.dialog || won state) do
    stopSolving
    action

cancel :: forall o m. MonadAff m => App o m Unit
cancel = do
  stopSolving
  H.modify_ _ { dialog = Nothing, selection = Nothing, press = Nothing, hint = Nothing, message = "" }
  stopThinking

openDialog :: forall o m. MonadAff m => Dialog -> App o m Unit
openDialog dialog = do
  stopSolving
  accrueTime
  H.modify_ _ { dialog = Just dialog, selection = Nothing, press = Nothing, dealInput = "" }
  H.liftEffect $ Browser.focusFirst case dialog of
    SelectGame -> "#deal-number"
    _ -> ".dialog .primary"

-- | Add the time since the last call, if the clock was running. The cap keeps
-- | a sleeping computer from counting as play.
accrueTime :: forall o m. MonadAff m => App o m Unit
accrueTime = do
  time <- H.liftEffect currentTime
  H.modify_ \s ->
    let
      running = s.game.started && not (s.paused || s.hidden || isJust s.dialog || won s)
      spent = max 0.0 (min 2000.0 (time - s.lastTick))
    in
      s
        { lastTick = time
        , game = if running then s.game { elapsed = s.game.elapsed + spent } else s.game
        }

saveGame :: forall o m. MonadAff m => App o m Unit
saveGame = do
  game <- H.gets _.game
  saved <- H.liftEffect (Storage.saveGame game)
  unless saved (say "This browser is blocking storage, so progress won't be saved.")

stopThinking :: forall o m. MonadAff m => App o m Unit
stopThinking = do
  H.modify_ _ { thinking = false }
  H.liftEffect Browser.cancelSolver

stopSolving :: forall o m. MonadAff m => App o m Unit
stopSolving = do
  solving <- H.gets _.solving
  when solving do
    H.modify_ _ { solving = false, message = "" }
    stopThinking

-- | Ask the worker for a winning line from the present position.
findSolution :: forall o m. MonadAff m => App o m Unit
findSolution = do
  b <- H.gets present
  H.modify_ _ { thinking = true, message = searching }
  reply <- H.liftEffect HS.create
  void $ H.subscribe reply.emitter
  H.liftEffect $ Browser.askSolver (encodeBoard b)
    (HS.notify reply.listener <<< SolverReplied (boardKey b))

-- | Play the next move of the winning line, or go and find one.
solveStep :: forall o m. MonadAff m => App o m Unit
solveStep = do
  state <- H.get
  when (state.solving && not state.thinking) $
    case M.lookup (boardKey (present state)) state.solution of
      Nothing -> findSolution
      Just move -> do
        H.modify_ _ { game = state.game { autoSolved = true } }
        void $ tryMove { from: move.from, grabbed: move.count } move.to
        solving <- H.gets _.solving
        when solving (say "Solving. Press Stop or click a card to take over.")

-- | Update the game after any change of position.
changeBoard :: forall o m. MonadAff m => (Game -> Game) -> App o m Unit
changeBoard f = do
  accrueTime
  stopThinking
  H.modify_ \s -> s { game = f s.game, selection = Nothing, hint = Nothing, message = "" }
  saveGame

-- | Handle a position that may have ended the game.
settle :: forall o m. MonadAff m => App o m Unit
settle = do
  finished <- H.gets won
  if finished then do
    autoSolved <- H.gets _.game.autoSolved
    if autoSolved then openDialog WonDialog
    else do
      recordResult true
      say "You won!"
      over <- H.liftEffect HS.create
      void $ H.subscribe over.emitter
      H.liftEffect $ celebrate (HS.notify over.listener CelebrationOver)
  else announceIfStuck

announceIfStuck :: forall o m. MonadAff m => App o m Unit
announceIfStuck = do
  stuck <- H.gets (isStuck <<< present)
  when stuck (openDialog StuckDialog)

-- | Add the current game to the log. The log is read afresh in case another
-- | tab has added to it.
recordResult :: forall o m. MonadAff m => Boolean -> App o m Unit
recordResult isWin = do
  game <- H.gets _.game
  finishedAt <- H.liftEffect currentTime
  stored <- H.liftEffect Storage.loadLog
  let
    log = record
      { id: game.id
      , deal: game.deal
      , won: isWin
      , duration: game.elapsed
      , moves: History.moveCount game.history
      , undos: game.undos
      , hints: game.hints
      , finishedAt
      }
      stored
  void $ H.liftEffect (Storage.saveLog log)
  H.modify_ _ { log = log }

startDeal :: forall o m. MonadAff m => NewDeal -> App o m Unit
startDeal next = do
  stopSolving
  accrueTime
  state <- H.get
  when (state.game.started && not (won state || state.game.autoSolved)) (recordResult false)
  number <- case next of
    Random -> H.liftEffect (randomInt 1 maxDeal)
    Restart -> pure state.game.deal
    Numbered n -> pure n
  time <- H.liftEffect currentTime
  salt <- H.liftEffect (randomInt 0 999999999)
  H.modify_ _ { dialog = Nothing, paused = false, press = Nothing, solution = M.empty }
  changeBoard (const (newGame (joinWith "-" [ show time, show salt ]) number))

-- | Returns whether the move was legal, and so made.
tryMove :: forall o m. MonadAff m => { from :: Pile, grabbed :: Int } -> Pile -> App o m Boolean
tryMove selection to = do
  state <- H.get
  let
    next = do
      move <- resolveMove (present state) selection to
      History.advance state.autoPlay move state.game.history
  case next of
    Nothing -> pure false
    Just history -> do
      time <- H.liftEffect currentTime
      changeBoard _ { history = history, started = true }
      H.modify_ _ { movedAt = time }
      settle
      pure true

toFreeCell :: forall o m. MonadAff m => Pile -> App o m Unit
toFreeCell from = do
  b <- H.gets present
  case firstEmptyCell b of
    Just i -> void (tryMove { from, grabbed: 1 } (Cell i))
    Nothing -> do
      H.modify_ _ { selection = Nothing }
      say "All free cells are full."

select :: forall o m. Pile -> Int -> App o m Unit
select pile grabbed = do
  b <- H.gets present
  let
    count = case pile of
      Column i | grabbed == 0 -> runLength (column i b)
      Column _ -> grabbed
      _ -> 1
  if isNothing (topCard pile b) then H.modify_ _ { selection = Nothing }
  else H.modify_ _ { selection = Just { from: pile, grabbed: count }, hint = Nothing, message = "" }

-- | A click: select a pile, or move the selection to it. `grabbed` is the
-- | number of cards under the pointer, or 0 for the longest run.
tap :: forall o m. MonadAff m => Pile -> Int -> App o m Unit
tap pile grabbed = do
  selection <- H.gets _.selection
  case selection of
    Nothing -> select pile grabbed
    Just s | s.from == pile -> H.modify_ _ { selection = Nothing }
    Just s -> do
      moved <- tryMove s pile
      unless moved do
        select pile grabbed
        say (blocked s.from pile)

-- | A pile's shortcut key.
choosePile :: forall o m. MonadAff m => Pile -> App o m Unit
choosePile pile = do
  selection <- H.gets _.selection
  case selection, pile of
    Just s, Column _ | s.from == pile -> toFreeCell pile
    Nothing, Foundation -> say "Select a card first, then press F."
    Nothing, _ -> do
      select pile 0
      chosen <- H.gets _.selection
      when (isNothing chosen) (say ("There is nothing in " <> show pile <> "."))
    _, _ -> tap pile 0

blocked :: Pile -> Pile -> String
blocked from to = "Can't move from " <> show from <> " to " <> show to <> "."

showHint :: forall o m. String -> Move -> App o m Unit
showHint prefix move = H.modify_ \s ->
  let
    b = present s
    name = case move.from of
      Column i -> A.index (column i b) (A.length (column i b) - move.count)
      _ -> topCard move.from b
    cards = maybe "" cardName name <> if move.count > 1 then " and the cards on it" else ""
  in
    s
      { hint = Just move
      , message = prefix <> ": move " <> cards <> " to " <> show move.to <> "."
      , game = s.game { hints = s.game.hints + 1 }
      }

showOutcome :: forall o m. MonadAff m => Nullable Json -> App o m Unit
showOutcome reply = do
  b <- H.gets present
  solving <- H.gets _.solving
  case toMaybe reply >>= decodeOutcome of
    Just (Solved moves) -> do
      -- Remember the whole line so that following hints never go in circles.
      let
        walk = foldl
          (\acc m -> { board: applyMove m acc.board, line: M.insert (boardKey acc.board) m acc.line })
          { board: b, line: M.empty }
          moves
      H.modify_ _ { solution = walk.line }
      unless solving $ traverse_ (showHint "Hint") (A.head moves)
    Just Unwinnable -> stopSolving *> say "This position can't be won. Try undoing."
    Just (GaveUp _) | solving ->
      stopSolving *> say "No winning line found from here. Undo a few moves and try again."
    Just (GaveUp moves) ->
      traverse_ (showHint "Best guess, not proven to win") (A.head (moves <> legalMoves b))
    Nothing -> stopSolving *> say "Hint and Solve aren't available: the solver couldn't start."
