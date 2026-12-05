module Board
  ( emptyBoard
  , fromList
  , toList
  , getCell
  , setCell
  , boardWidth
  , boardHeight
  , dimensions
  , mapBoard
  , zipBoards
  , neighbors
  , toroidalCoord
  , countNeighbors
  , rows
  , cols
  ) where

import Types
import Data.Maybe (fromMaybe)

-- | Create an empty board of given dimensions (all cells dead).
emptyBoard :: Dimensions -> Board
emptyBoard (Dimensions w h) =
  Board $ replicate h (replicate w Dead)

-- | Create a board from a list of lists.
-- The outer list represents rows, inner lists represent columns.
fromList :: [[Cell]] -> Board
fromList = Board

-- | Convert a board to a list of lists.
toList :: Board -> [[Cell]]
toList (Board b) = b

-- | Safe head function.
safeHead :: [a] -> Maybe a
safeHead []    = Nothing
safeHead (x:_) = Just x

-- | Get the cell at a given coordinate (with toroidal wrapping).
getCell :: Board -> Coord -> Cell
getCell (Board b) (Coord (r, c)) =
  let h = length b
      w = fromMaybe 0 (safeHead b >>= \row -> Just (length row))
      r' = ((r `mod` h) + h) `mod` h
      c' = ((c `mod` w) + w) `mod` w
  in (b !! r') !! c'

-- | Set a cell at a given coordinate (with toroidal wrapping).
-- Returns a new board (immutable update).
setCell :: Board -> Coord -> Cell -> Board
setCell (Board b) (Coord (r, c)) cell =
  let h = length b
      w = fromMaybe 0 (safeHead b >>= \row -> Just (length row))
      r' = ((r `mod` h) + h) `mod` h
      c' = ((c `mod` w) + w) `mod` w
      newRow = take c' (b !! r') ++ [cell] ++ drop (c' + 1) (b !! r')
      newBoard = take r' b ++ [newRow] ++ drop (r' + 1) b
  in Board newBoard

-- | Get board width.
boardWidth :: Board -> Int
boardWidth (Board b) = fromMaybe 0 (safeHead b >>= \row -> Just (length row))

-- | Get board height.
boardHeight :: Board -> Int
boardHeight (Board b) = length b

-- | Get board dimensions.
dimensions :: Board -> Dimensions
dimensions b = Dimensions (boardWidth b) (boardHeight b)

-- | Get the rows of the board.
rows :: Board -> [[Cell]]
rows = toList

-- | Get the columns of the board (transpose).
cols :: Board -> [[Cell]]
cols (Board b) = transpose b
  where
    transpose [] = []
    transpose xss
      | all null xss = []
      | otherwise    = map safeHead' xss : transpose (map safeTail xss)
    safeHead' []    = Dead  -- Default value, shouldn't happen with valid board
    safeHead' (x:_) = x
    safeTail []     = []
    safeTail (_:xs) = xs

-- | Apply a function to every cell in the board.
mapBoard :: (Cell -> Cell) -> Board -> Board
mapBoard f (Board b) = Board $ map (map f) b

-- | Zip two boards with a binary function.
zipBoards :: (Cell -> Cell -> Cell) -> Board -> Board -> Board
zipBoards f (Board b1) (Board b2) =
  Board $ zipWith (zipWith f) b1 b2

-- | Get the 8 neighboring coordinates of a cell (Moore neighborhood).
-- Uses toroidal (wrap-around) topology.
neighbors :: Dimensions -> Coord -> [Coord]
neighbors (Dimensions w h) (Coord (r, c)) =
  [ Coord (((r + dr) `mod` h + h) `mod` h, ((c + dc) `mod` w + w) `mod` w)
  | dr <- [-1, 0, 1]
  , dc <- [-1, 0, 1]
  , not (dr == 0 && dc == 0)
  ]

-- | Convert a coordinate to its toroidal equivalent within dimensions.
toroidalCoord :: Dimensions -> Coord -> Coord
toroidalCoord (Dimensions w h) (Coord (r, c)) =
  Coord (((r `mod` h) + h) `mod` h, ((c `mod` w) + w) `mod` w)

-- | Count live neighbors of a cell at given coordinate.
countNeighbors :: Board -> Coord -> Int
countNeighbors board coord =
  length $ filter (== Alive) $ map (getCell board) $ neighbors (dimensions board) coord