{-# LANGUAGE NamedFieldPuns #-}

module Render
  ( renderBoard
  , renderBoardHalfBlock
  , renderBoardWithStats
  , renderFrame
  , animate
  , CellChar(..)
  , ColorConfig(..)
  , defaultCellChar
  , squareCellChar
  , halfBlockCellChar
  , defaultColorConfig
  , noColorConfig
  ) where

import Types
import Board
import Statistics
import Control.Concurrent (threadDelay)
import System.IO (hFlush, stdout)

-- | ANSI escape codes for terminal control
clearScreenCode :: String
clearScreenCode = "\ESC[2J"

cursorHomeCode :: String
cursorHomeCode = "\ESC[H"

hideCursorCode :: String
hideCursorCode = "\ESC[?25l"

showCursorCode :: String
showCursorCode = "\ESC[?25h"

-- | ANSI color codes
colorReset :: String
colorReset = "\ESC[0m"

colorGreen :: String
colorGreen = "\ESC[32m"

colorBrightGreen :: String
colorBrightGreen = "\ESC[92m"

colorRed :: String
colorRed = "\ESC[31m"

colorBlue :: String
colorBlue = "\ESC[34m"

colorCyan :: String
colorCyan = "\ESC[36m"

colorYellow :: String
colorYellow = "\ESC[33m"

colorGray :: String
colorGray = "\ESC[90m"

colorWhite :: String
colorWhite = "\ESC[97m"

bgBlack :: String
bgBlack = "\ESC[40m"

bgDarkGray :: String
bgDarkGray = "\ESC[100m"

-- | Color configuration for rendering
data ColorConfig = ColorConfig
  { aliveColor   :: String  -- ANSI code for alive cells
  , deadColor    :: String  -- ANSI code for dead cells
  , borderColor  :: String  -- ANSI code for borders
  , statsColor   :: String  -- ANSI code for statistics
  , useColor     :: Bool    -- Enable/disable color output
  }

-- | Default color configuration (green alive, gray dead)
defaultColorConfig :: ColorConfig
defaultColorConfig = ColorConfig
  { aliveColor  = colorBrightGreen
  , deadColor   = colorGray
  , borderColor = colorCyan
  , statsColor  = colorYellow
  , useColor    = True
  }

-- | No-color configuration (for terminals without ANSI support)
noColorConfig :: ColorConfig
noColorConfig = ColorConfig
  { aliveColor  = ""
  , deadColor   = ""
  , borderColor = ""
  , statsColor  = ""
  , useColor    = False
  }

-- | Characters used to represent cell states.
data CellChar = CellChar
  { aliveChar  :: Char
  , deadChar   :: Char
  , borderChar :: Char
  }

-- | Default ASCII characters for rendering (rectangular cells).
defaultCellChar :: CellChar
defaultCellChar = CellChar '█' ' ' '·'

-- | Square cell characters (each cell = 2 chars wide).
squareCellChar :: CellChar
squareCellChar = CellChar '█' ' ' '·'

-- | Half-block cell characters (uses upper ▀ and lower ▄ half blocks).
halfBlockCellChar :: CellChar
halfBlockCellChar = CellChar '█' ' ' '·'

-- | Apply color if enabled, otherwise return plain string.
colorize :: ColorConfig -> String -> String -> String
colorize cfg colorCode str =
  if useColor cfg
    then colorCode ++ str ++ colorReset
    else str

-- | Render a board as a list of strings (one per row) with square cells.
-- Each cell is rendered as 2 characters wide for square appearance.
renderBoard :: ColorConfig -> CellChar -> Board -> [String]
renderBoard cfg chars board =
  let boardRows = toList board
      w = boardWidth board
      -- Double width for square cells + borders
      borderStr = colorize cfg (borderColor cfg) (replicate (w * 2 + 2) (borderChar chars))
      renderRow row =
        colorize cfg (borderColor cfg) [borderChar chars] ++
        concatMap (cellToChar cfg chars) row ++
        colorize cfg (borderColor cfg) [borderChar chars]
      cellToChar cfg' CellChar{aliveChar} Alive =
        colorize cfg' (aliveColor cfg') [aliveChar, aliveChar]
      cellToChar cfg' CellChar{deadChar} Dead =
        colorize cfg' (deadColor cfg') [deadChar, deadChar]
  in borderStr : map renderRow boardRows ++ [borderStr]

-- | Render using Unicode half-blocks for true square cells.
-- Packs 2 board rows into 1 terminal row using ▀ (upper) and ▄ (lower) half blocks.
renderBoardHalfBlock :: ColorConfig -> CellChar -> Board -> [String]
renderBoardHalfBlock cfg chars board =
  let boardRows = toList board
      w = boardWidth board
      h = boardHeight board
      -- Border pieces
      topBorder    = colorize cfg (borderColor cfg) ("┌" ++ replicate (w * 2) '─' ++ "┐")
      bottomBorder = colorize cfg (borderColor cfg) ("└" ++ replicate (w * 2) '─' ++ "┘")
      sideBorder   = colorize cfg (borderColor cfg) "│"
      -- Half-block characters
      fullBlock  = colorize cfg (aliveColor cfg) "██"
      upperHalf  = colorize cfg (aliveColor cfg) "▀▀"
      lowerHalf  = colorize cfg (aliveColor cfg) "▄▄"
      emptyBlock = colorize cfg (deadColor cfg) "  "
      -- Render a pair of rows
      renderRowPair (row1, row2) =
        sideBorder ++ concatMap (halfBlockPair cfg) (zip row1 row2) ++ sideBorder
      halfBlockPair cfg' (c1, c2) =
        case (c1, c2) of
          (Alive, Alive) -> fullBlock
          (Alive, Dead)  -> upperHalf
          (Dead, Alive)  -> lowerHalf
          (Dead, Dead)   -> emptyBlock
      -- Handle odd number of rows by pairing last row with empty row
      pairRows [] = []
      pairRows [r] = [(r, replicate w Dead)]
      pairRows (r1:r2:rs) = (r1, r2) : pairRows rs
      rowPairs = pairRows boardRows
  in topBorder : map renderRowPair rowPairs ++ [bottomBorder]

-- | Render a board with statistics.
renderBoardWithStats :: ColorConfig -> CellChar -> Board -> Maybe PopulationStats -> [String]
renderBoardWithStats cfg chars board mStats =
  let boardLines = renderBoard cfg chars board
      statsLines = case mStats of
        Nothing -> []
        Just stats -> ["", colorize cfg (statsColor cfg) (formatStats stats)]
  in boardLines ++ statsLines

-- | Render using half-blocks with statistics.
renderBoardWithStatsHalfBlock :: ColorConfig -> CellChar -> Board -> Maybe PopulationStats -> [String]
renderBoardWithStatsHalfBlock cfg chars board mStats =
  let boardLines = renderBoardHalfBlock cfg chars board
      statsLines = case mStats of
        Nothing -> []
        Just stats -> ["", colorize cfg (statsColor cfg) (formatStats stats)]
  in boardLines ++ statsLines

-- | Clear the terminal screen and move cursor to home position.
clearScreenAndHome :: IO ()
clearScreenAndHome = do
  putStr clearScreenCode
  putStr cursorHomeCode
  hFlush stdout

-- | Render a frame to the terminal with optional statistics.
renderFrame :: ColorConfig -> CellChar -> Board -> Maybe PopulationStats -> Bool -> IO ()
renderFrame cfg chars board mStats useHalfBlocks = do
  let lines = if useHalfBlocks
        then renderBoardWithStatsHalfBlock cfg chars board mStats
        else renderBoardWithStats cfg chars board mStats
  clearScreenAndHome
  mapM_ putStrLn lines

-- | Animate a sequence of boards in the terminal.
animate :: Int -> ColorConfig -> CellChar -> [Board] -> [PopulationStats] -> Bool -> IO ()
animate delayMs cfg chars boards stats useHalfBlocks = do
  putStr hideCursorCode
  hFlush stdout
  mapM_ (\(board, stat) -> do
    renderFrame cfg chars board (Just stat) useHalfBlocks
    threadDelay (delayMs * 1000)
    ) (zip boards stats)
  putStr showCursorCode
  hFlush stdout