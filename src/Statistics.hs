module Statistics
  ( PopulationStats(..)
  , computeStats
  , statsHistory
  , formatStats
  ) where

import Types
import Board

-- | Compute population statistics for a board at a given generation.
computeStats :: Board -> Generation -> PopulationStats
computeStats board gen =
  let cells = concat $ toList board
      total = length cells
      alive = length $ filter (== Alive) cells
      dead = total - alive
      percent = if total > 0 then fromIntegral alive / fromIntegral total * 100 else 0
  in PopulationStats total alive dead percent gen

-- | Compute statistics for a history of boards.
statsHistory :: [Board] -> [PopulationStats]
statsHistory boards =
  zipWith computeStats boards [Generation 0..]

-- | Format statistics for display.
formatStats :: PopulationStats -> String
formatStats (PopulationStats total alive dead percent gen) =
  "Gen: " ++ show gen ++
  " | Alive: " ++ show alive ++
  " | Dead: " ++ show dead ++
  " | Total: " ++ show total ++
  " | " ++ printf percent ++ " alive"
  where
    printf :: Double -> String
    printf x =
      let truncated = (fromIntegral (floor (x * 10)) :: Double) / 10
      in show truncated ++ "%"