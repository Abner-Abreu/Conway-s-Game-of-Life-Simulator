module Evolution
  ( nextGeneration
  , evolve
  , generations
  , conwayRule
  , willBeAlive
  ) where

import Types
import Board

-- | Conway's Game of Life rule:
-- A live cell with 2 or 3 live neighbors survives.
-- A dead cell with exactly 3 live neighbors becomes alive.
-- All other cells die or remain dead.
conwayRule :: Cell -> Int -> Cell
conwayRule Alive n
  | n == 2 || n == 3 = Alive
  | otherwise        = Dead
conwayRule Dead n
  | n == 3           = Alive
  | otherwise        = Dead

-- | Determine if a cell will be alive in the next generation.
willBeAlive :: Board -> Coord -> Cell
willBeAlive board coord =
  let current = getCell board coord
      n = countNeighbors board coord
  in conwayRule current n

-- | Compute the next generation of the board.
-- Uses referential transparency - pure function with no side effects.
nextGeneration :: Board -> Board
nextGeneration board =
  let dims = dimensions board
      coords = [ Coord (r, c) | r <- [0..height dims - 1], c <- [0..width dims - 1] ]
      newCells = map (willBeAlive board) coords
  in fromList $ chunksOf (width dims) newCells
  where
    chunksOf _ [] = []
    chunksOf n xs = take n xs : chunksOf n (drop n xs)

-- | Generate an infinite list of board generations using lazy evaluation.
-- This demonstrates the power of Haskell's lazy evaluation with `iterate`.
-- The list is infinite but only evaluated as needed.
generations :: Board -> [Board]
generations = iterate nextGeneration

-- | Evolve the board for a specific number of generations.
-- Takes the first n generations from the infinite list.
evolve :: Int -> Board -> [Board]
evolve n initial = take (n + 1) $ generations initial