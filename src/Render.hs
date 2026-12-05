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

colorBrightGreen :: String
colorBrightGreen = "\ESC[92m"

colorCyan :: String
colorCyan = "\ESC[36m"

colorYellow :: String
colorYellow = "\ESC[33m"

colorGray :: String
colorGray = "\ESC[90m"

-- | Color configuration for rendering
data ColorConfig = ColorConfig
  { aliveColor   :: String
  , deadColor    :: String
  , borderColor  :: String
  , statsColor   :: String
  , useColor     :: Bool
  }

-- | Default color configuration
defaultColorConfig :: ColorConfig
defaultColorConfig = ColorConfig
  { aliveColor  = colorBrightGreen
  , deadColor   = colorGray
  , borderColor = colorCyan
  , statsColor  = colorYellow
  , useColor    = True
  }

-- | No-color configuration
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

-- | Default ASCII characters
defaultCellChar :: CellChar
defaultCellChar = CellChar '█' ' ' '·'

-- | Square cell characters (each cell = 2 chars wide)
squareCellChar :: CellChar
squareCellChar = CellChar '█' ' ' '·'

-- | Half-block cell characters
halfBlockCellChar :: CellChar
halfBlockCellChar = CellChar '█' ' ' '·'

-- | Apply color if enabled
colorize :: ColorConfig -> String -> String -> String
colorize cfg colorCode str =
  if useColor cfg
    then colorCode ++ str ++ colorReset
    else str

-- | Enable ANSI (no-op - requires terminal with ANSI support)
enableWindowsANSI :: IO ()
enableWindowsANSI = return ()

-- | Render a board as a list of strings with square cells (2 chars wide)
-- Uses Unicode box-drawing characters for borders
renderBoard :: ColorConfig -> CellChar -> Board -> [String]
renderBoard cfg chars board =
  let boardRows = toList board
      w = boardWidth board
      topBorder    = colorize cfg (borderColor cfg) ("┌" ++ replicate (w * 2) '─' ++ "┐")
      bottomBorder = colorize cfg (borderColor cfg) ("└" ++ replicate (w * 2) '─' ++ "┘")
      sideBorder   = colorize cfg (borderColor cfg) "│"
      renderRow row =
        sideBorder ++ concatMap (cellToChar cfg chars) row ++ sideBorder
      cellToChar cfg' CellChar{aliveChar} Alive =
        colorize cfg' (aliveColor cfg') [aliveChar, aliveChar]
      cellToChar cfg' CellChar{deadChar} Dead =
        colorize cfg' (deadColor cfg') [deadChar, deadChar]
  in topBorder : map renderRow boardRows ++ [bottomBorder]

-- | Render using Unicode half-blocks (2 board rows per terminal row)
renderBoardHalfBlock :: ColorConfig -> CellChar -> Board -> [String]
renderBoardHalfBlock cfg _chars board =
  let boardRows = toList board
      w = boardWidth board
      topBorder    = colorize cfg (borderColor cfg) ("┌" ++ replicate (w * 2) '─' ++ "┐")
      bottomBorder = colorize cfg (borderColor cfg) ("└" ++ replicate (w * 2) '─' ++ "┘")
      sideBorder   = colorize cfg (borderColor cfg) "│"
      fullBlock  = colorize cfg (aliveColor cfg) "██"
      upperHalf  = colorize cfg (aliveColor cfg) "▀▀"
      lowerHalf  = colorize cfg (aliveColor cfg) "▄▄"
      emptyBlock = colorize cfg (deadColor cfg) "  "
      renderRowPair (row1, row2) =
        sideBorder ++ concatMap (halfBlockPair cfg) (zip row1 row2) ++ sideBorder
      halfBlockPair cfg' (c1, c2) =
        case (c1, c2) of
          (Alive, Alive) -> fullBlock
          (Alive, Dead)  -> upperHalf
          (Dead, Alive)  -> lowerHalf
          (Dead, Dead)   -> emptyBlock
      pairRows [] = []
      pairRows [r] = [(r, replicate w Dead)]
      pairRows (r1:r2:rs) = (r1, r2) : pairRows rs
      rowPairs = pairRows boardRows
  in topBorder : map renderRowPair rowPairs ++ [bottomBorder]

-- | Render board with statistics
renderBoardWithStats :: ColorConfig -> CellChar -> Board -> Maybe PopulationStats -> [String]
renderBoardWithStats cfg chars board mStats =
  let boardLines = renderBoard cfg chars board
      statsLines = case mStats of
        Nothing -> []
        Just stats -> ["", colorize cfg (statsColor cfg) (formatStats stats)]
  in boardLines ++ statsLines

-- | Render half-block board with statistics
renderBoardWithStatsHalfBlock :: ColorConfig -> CellChar -> Board -> Maybe PopulationStats -> [String]
renderBoardWithStatsHalfBlock cfg chars board mStats =
  let boardLines = renderBoardHalfBlock cfg chars board
      statsLines = case mStats of
        Nothing -> []
        Just stats -> ["", colorize cfg (statsColor cfg) (formatStats stats)]
  in boardLines ++ statsLines

-- | Clear screen and home cursor
clearScreenAndHome :: IO ()
clearScreenAndHome = do
  putStr clearScreenCode
  putStr cursorHomeCode
  hFlush stdout

-- | Render a frame
renderFrame :: ColorConfig -> CellChar -> Board -> Maybe PopulationStats -> Bool -> IO ()
renderFrame cfg chars board mStats useHalfBlocks = do
  clearScreenAndHome
  let lines = if useHalfBlocks
        then renderBoardWithStatsHalfBlock cfg chars board mStats
        else renderBoardWithStats cfg chars board mStats
  mapM_ putStrLn lines
  hFlush stdout

-- | Animate a sequence of boards
animate :: Int -> ColorConfig -> CellChar -> [Board] -> [PopulationStats] -> Bool -> IO ()
animate delayMs cfg chars boards stats useHalfBlocks = do
  enableWindowsANSI
  putStr hideCursorCode
  hFlush stdout
  mapM_ (\(board, stat) -> do
    renderFrame cfg chars board (Just stat) useHalfBlocks
    threadDelay (delayMs * 1000)
    ) (zip boards stats)
  putStr showCursorCode
  hFlush stdout