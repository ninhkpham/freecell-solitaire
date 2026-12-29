module FreeCell.Game where

import Prelude

import Data.Array as A
import Data.Foldable (all, sum)
import Data.Int (pow)
import Data.Maybe (Maybe(..), fromMaybe, isNothing)
import FreeCell.Card (Card, isRed, rank, stacksOn, suit)

type Board =
  { columns :: Array (Array Card) -- last card is the uncovered one
  , cells :: Array (Maybe Card)
  , foundations :: Array Int -- highest rank played, by suit
  }

data Pile = Column Int | Cell Int | Foundation

derive instance Eq Pile
derive instance Ord Pile

instance Show Pile where
  show = case _ of
    Column i -> "column " <> show (i + 1)
    Cell i -> "free cell " <> show (i + 1)
    Foundation -> "the foundation"

type Move = { from :: Pile, to :: Pile, count :: Int }

column :: Int -> Board -> Array Card
column i board = fromMaybe [] (A.index board.columns i)

cell :: Int -> Board -> Maybe Card
cell i board = join (A.index board.cells i)

foundation :: Int -> Board -> Int
foundation s board = fromMaybe 0 (A.index board.foundations s)

-- | The single card a pile offers for play.
topCard :: Pile -> Board -> Maybe Card
topCard pile board = case pile of
  Column i -> A.last (column i board)
  Cell i -> cell i board
  Foundation -> Nothing

emptyCells :: Board -> Int
emptyCells board = A.length (A.filter isNothing board.cells)

firstEmptyCell :: Board -> Maybe Int
firstEmptyCell board = A.findIndex isNothing board.cells

emptyColumns :: Board -> Int
emptyColumns board = A.length (A.filter A.null board.columns)

-- | Length of the ordered run at the end of a column.
runLength :: Array Card -> Int
runLength cards = go 1 (A.length cards - 1)
  where
  go n i
    | i < 0 = 0
    | i == 0 = n
    | otherwise = case A.index cards i, A.index cards (i - 1) of
        Just upper, Just lower | stacksOn upper lower -> go (n + 1) (i - 1)
        _, _ -> n

-- | How many cards can be moved at once. An empty destination column cannot
-- | also be used as temporary space.
moveLimit :: Boolean -> Board -> Int
moveLimit toEmpty board =
  (emptyCells board + 1) * pow 2 (emptyColumns board - if toEmpty then 1 else 0)

fitsFoundation :: Board -> Card -> Boolean
fitsFoundation board card = foundation (suit card) board + 1 == rank card

isLegal :: Board -> Move -> Boolean
isLegal board { from, to, count } = from /= to && count >= 1 && case from, to of
  Column i, Column j ->
    let
      source = column i board
      target = column j board
    in
      count <= runLength source
        && count <= moveLimit (A.null target) board
        && j >= 0
        && j < 8
        && case A.last target, A.index source (A.length source - count) of
          Nothing, Just _ -> true
          Just lower, Just upper -> stacksOn upper lower
          _, _ -> false
  _, _ | count /= 1 -> false
  _, Column j -> j >= 0 && j < 8 && case topCard from board, A.last (column j board) of
    Just _, Nothing -> true
    Just upper, Just lower -> stacksOn upper lower
    _, _ -> false
  _, Cell j -> A.index board.cells j == Just Nothing && case topCard from board of
    Just _ -> true
    Nothing -> false
  _, Foundation -> case topCard from board of
    Just card -> fitsFoundation board card
    Nothing -> false

-- | Apply a move without checking it. Use `play` for untrusted moves.
applyMove :: Move -> Board -> Board
applyMove { from, to, count } board = put (take board)
  where
  moving = case from of
    Column i -> A.takeEnd count (column i board)
    _ -> A.fromFoldable (topCard from board)

  take b = case from of
    Column i -> b { columns = modify i (A.dropEnd count) b.columns }
    Cell i -> b { cells = modify i (const Nothing) b.cells }
    Foundation -> b

  put b = case to of
    Column j -> b { columns = modify j (_ <> moving) b.columns }
    Cell j -> b { cells = modify j (const (A.head moving)) b.cells }
    Foundation -> case A.head moving of
      Just card -> b { foundations = modify (suit card) (_ + 1) b.foundations }
      Nothing -> b

  modify :: forall a. Int -> (a -> a) -> Array a -> Array a
  modify i f xs = fromMaybe xs (A.modifyAt i f xs)

play :: Move -> Board -> Maybe Board
play move board
  | isLegal board move = Just (applyMove move board)
  | otherwise = Nothing

-- | The move a player means by "take this pile there". `grabbed` caps how many
-- | cards go to an empty column; onto a card, the ranks decide the count.
resolveMove :: Board -> { from :: Pile, grabbed :: Int } -> Pile -> Maybe Move
resolveMove board { from, grabbed } to =
  if isLegal board move then Just move else Nothing
  where
  move = { from, to, count }
  count = case from, to of
    Column i, Column j -> case A.last (column j board), A.last (column i board) of
      Just target, Just top -> rank target - rank top
      _, _ -> min grabbed (moveLimit true board)
    _, _ -> 1

-- | Every distinct legal move. Empty cells are interchangeable, as are empty
-- | columns, so only the first of each is offered.
legalMoves :: Board -> Array Move
legalMoves board = toFoundation <> toColumns <> toCells
  where
  sources = (Column <$> A.range 0 7) <> (Cell <$> A.range 0 3)
  firstEmpty = A.findIndex A.null board.columns

  toFoundation = A.filter (isLegal board)
    (sources <#> \from -> { from, to: Foundation, count: 1 })

  toColumns = do
    from <- sources
    j <- A.range 0 7
    if A.null (column j board) then
      if firstEmpty == Just j then intoEmpty from j else []
    else
      A.fromFoldable (resolveMove board { from, grabbed: 1 } (Column j))

  intoEmpty from j = case from of
    Column i ->
      let
        source = column i board
        most = min (runLength source) (moveLimit true board)
      in
        -- Moving a whole column into an empty one changes nothing.
        A.filter (\m -> m.count < A.length source)
          (if most < 1 then [] else A.range 1 most <#> { from, to: Column j, count: _ })
    _ -> A.filter (isLegal board) [ { from, to: Column j, count: 1 } ]

  toCells = case firstEmptyCell board of
    Nothing -> []
    Just c -> A.filter (isLegal board)
      (A.range 0 7 <#> \i -> { from: Column i, to: Cell c, count: 1 })

-- | A foundation move that can never hurt: no card still in play could need
-- | this one to be placed on.
safeMove :: Board -> Maybe Move
safeMove board = A.find safe candidates <#> { from: _, to: Foundation, count: 1 }
  where
  candidates = (Column <$> A.range 0 7) <> (Cell <$> A.range 0 3)
  safe pile = case topCard pile board of
    Nothing -> false
    Just card -> fitsFoundation board card && (rank card <= 2 || coveredBy card)
  coveredBy card =
    let
      need = rank card - 1
      opposite = if isRed card then [ 0, 3 ] else [ 1, 2 ]
    in
      all (\s -> foundation s board >= need) opposite

-- | Play safe foundation moves until there are none.
autoPlay :: Board -> { board :: Board, moves :: Array Move }
autoPlay start = go start []
  where
  go board moves = case safeMove board of
    Nothing -> { board, moves }
    Just m -> go (applyMove m board) (A.snoc moves m)

isWon :: Board -> Boolean
isWon board = sum board.foundations == 52

isStuck :: Board -> Boolean
isStuck board = not (isWon board) && A.null (legalMoves board)
