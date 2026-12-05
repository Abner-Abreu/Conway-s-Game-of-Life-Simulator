module Patterns
  ( placePattern
  , patternCoords
  , randomBoard
  , gliderCoords
  , blinkerCoords
  , pulsarCoords
  ) where

import Types
import Board
import System.Random (newStdGen, randomRs)

-- | Coordinates for the Glider pattern (relative to origin).
gliderCoords :: [Coord]
gliderCoords =
  [ Coord (0, 1)
  , Coord (1, 2)
  , Coord (2, 0)
  , Coord (2, 1)
  , Coord (2, 2)
  ]

-- | Coordinates for the Blinker pattern (relative to origin).
blinkerCoords :: [Coord]
blinkerCoords =
  [ Coord (0, 0)
  , Coord (0, 1)
  , Coord (0, 2)
  ]

-- | Coordinates for the Pulsar pattern (relative to origin).
-- The pulsar is a period-3 oscillator (13x13 pattern).
-- Standard pulsar pattern from Conway's Game of Life.
pulsarCoords :: [Coord]
pulsarCoords =
  -- Top section (rows 0-2): two 3-blocks separated by 3 columns
  [ Coord (0, 2), Coord (0, 3), Coord (0, 4)
  , Coord (0, 8), Coord (0, 9), Coord (0, 10)
  , Coord (1, 2), Coord (1, 3), Coord (1, 4)
  , Coord (1, 8), Coord (1, 9), Coord (1, 10)
  , Coord (2, 2), Coord (2, 3), Coord (2, 4)
  , Coord (2, 8), Coord (2, 9), Coord (2, 10)
  -- Row 3: empty
  -- Row 4-6: horizontal bars
  , Coord (4, 0), Coord (4, 1), Coord (4, 2)
  , Coord (4, 4), Coord (4, 5), Coord (4, 6)
  , Coord (4, 7), Coord (4, 8), Coord (4, 9)
  , Coord (4, 11), Coord (4, 12)
  , Coord (5, 0), Coord (5, 1), Coord (5, 2)
  , Coord (5, 4), Coord (5, 5), Coord (5, 6)
  , Coord (5, 7), Coord (5, 8), Coord (5, 9)
  , Coord (5, 11), Coord (5, 12)
  , Coord (6, 0), Coord (6, 1), Coord (6, 2)
  , Coord (6, 4), Coord (6, 5), Coord (6, 6)
  , Coord (6, 7), Coord (6, 8), Coord (6, 9)
  , Coord (6, 11), Coord (6, 12)
  -- Row 7: empty (center)
  -- Row 8-10: symmetric to rows 4-6
  , Coord (8, 0), Coord (8, 1), Coord (8, 2)
  , Coord (8, 4), Coord (8, 5), Coord (8, 6)
  , Coord (8, 7), Coord (8, 8), Coord (8, 9)
  , Coord (8, 11), Coord (8, 12)
  , Coord (9, 0), Coord (9, 1), Coord (9, 2)
  , Coord (9, 4), Coord (9, 5), Coord (9, 6)
  , Coord (9, 7), Coord (9, 8), Coord (9, 9)
  , Coord (9, 11), Coord (9, 12)
  , Coord (10, 0), Coord (10, 1), Coord (10, 2)
  , Coord (10, 4), Coord (10, 5), Coord (10, 6)
  , Coord (10, 7), Coord (10, 8), Coord (10, 9)
  , Coord (10, 11), Coord (10, 12)
  -- Row 11: empty
  -- Bottom section (rows 12-14): symmetric to rows 0-2
  , Coord (12, 2), Coord (12, 3), Coord (12, 4)
  , Coord (12, 8), Coord (12, 9), Coord (12, 10)
  , Coord (13, 2), Coord (13, 3), Coord (13, 4)
  , Coord (13, 8), Coord (13, 9), Coord (13, 10)
  , Coord (14, 2), Coord (14, 3), Coord (14, 4)
  , Coord (14, 8), Coord (14, 9), Coord (14, 10)
  ]

-- | Get coordinates for a given pattern centered on the board.
patternCoords :: Dimensions -> Pattern -> [Coord]
patternCoords dims pattern =
  case pattern of
    Glider      -> centerCoords dims gliderCoords
    Blinker     -> centerCoords dims blinkerCoords
    Pulsar      -> centerCoords dims pulsarCoords
    RandomPattern _ -> []  -- Random pattern handled separately

-- | Center a list of coordinates on the board.
centerCoords :: Dimensions -> [Coord] -> [Coord]
centerCoords (Dimensions w h) coords =
  let minRow = minimum [r | Coord (r, _) <- coords]
      maxRow = maximum [r | Coord (r, _) <- coords]
      minCol = minimum [c | Coord (_, c) <- coords]
      maxCol = maximum [c | Coord (_, c) <- coords]
      patternH = maxRow - minRow + 1
      patternW = maxCol - minCol + 1
      offsetR = (h - patternH) `div` 2 - minRow
      offsetC = (w - patternW) `div` 2 - minCol
  in map (\(Coord (r, c)) -> Coord (r + offsetR, c + offsetC)) coords

-- | Place a pattern on a board at centered position.
placePattern :: Board -> Pattern -> Board
placePattern board pattern =
  foldr (\coord b -> setCell b coord Alive) board (patternCoords (dimensions board) pattern)

-- | Generate a random board with given density of alive cells.
-- Uses the random package for random number generation.
randomBoard :: Dimensions -> Double -> IO Board
randomBoard (Dimensions w h) density = do
  gen <- newStdGen
  let cells = take (w * h) $ randomRs (0.0, 1.0) gen
      rowList = chunksOf w $ map (\x -> if x < density then Alive else Dead) cells
  return $ fromList rowList

-- | Split a list into chunks of given size.
chunksOf :: Int -> [a] -> [[a]]
chunksOf _ [] = []
chunksOf n xs = take n xs : chunksOf n (drop n xs)