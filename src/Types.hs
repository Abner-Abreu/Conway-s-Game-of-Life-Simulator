{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}

module Types
  ( Cell(..)
  , Board(..)
  , Dimensions(..)
  , Coord(..)
  , Pattern(..)
  , Generation(..)
  , PopulationStats(..)
  , Config(..)
  , defaultConfig
  ) where

import GHC.Generics (Generic)

-- | Represents the state of a cell in Conway's Game of Life.
-- Using an algebraic data type (ADT) to model the two possible states.
data Cell = Dead | Alive
  deriving (Eq, Show, Generic)

-- | A coordinate pair (row, column) on the board.
newtype Coord = Coord (Int, Int)
  deriving (Eq, Show, Ord, Generic)

-- | Board dimensions: width and height.
data Dimensions = Dimensions
  { width  :: Int
  , height :: Int
  }
  deriving (Eq, Show, Generic)

-- | The game board represented as a list of lists (rows of cells).
-- Uses a newtype wrapper to provide type safety and encapsulation.
newtype Board = Board { unBoard :: [[Cell]] }
  deriving (Eq, Show, Generic)

-- | Classic patterns that can be placed on the board.
data Pattern
  = Glider
  | Blinker
  | Pulsar
  | RandomPattern Double  -- ^ Random pattern with given density (0.0 to 1.0)
  deriving (Eq, Show, Generic)

-- | Generation counter for tracking simulation progress.
newtype Generation = Generation Int
  deriving (Eq, Show, Ord, Enum, Num, Generic)

-- | Population statistics for a given generation.
data PopulationStats = PopulationStats
  { totalCells     :: Int
  , aliveCells     :: Int
  , deadCells      :: Int
  , alivePercent   :: Double
  , generationNum  :: Generation
  } deriving (Eq, Show, Generic)

-- | Configuration for the simulation.
data Config = Config
  { cfgDimensions :: Dimensions
  , cfgGenerations :: Int
  , cfgDelayMs     :: Int
  , cfgPattern     :: Pattern
  , cfgShowStats   :: Bool
  } deriving (Eq, Show, Generic)

-- | Default configuration for the simulation.
defaultConfig :: Config
defaultConfig = Config
  { cfgDimensions = Dimensions 40 20
  , cfgGenerations = 100
  , cfgDelayMs = 100
  , cfgPattern = Glider
  , cfgShowStats = True
  }