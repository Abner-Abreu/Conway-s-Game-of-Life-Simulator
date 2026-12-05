{-# LANGUAGE NamedFieldPuns #-}

module Render
  ( renderBoard
  , renderBoardWithStats
  , renderFrame
  , animate
  , CellChar(..)
  , defaultCellChar
  , squareCellChar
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

-- | Characters used to represent cell states.
data CellChar = CellChar
  { aliveChar  :: Char
  , deadChar   :: Char
  , borderChar :: Char
  }

-- | Default ASCII characters for rendering (rectangular cells).
defaultCellChar :: CellChar
defaultCellChar = CellChar '█' ' ' '·'

-- | Square cell characters using double-width for better aspect ratio.
-- Each cell is rendered as 2 chars wide to compensate for terminal character aspect ratio.
squareCellChar :: CellChar
squareCellChar = CellChar '█' ' ' '·'

-- | Render a board as a list of strings (one per row) with square cells.
-- Each cell is rendered as 2 characters wide for square appearance.
renderBoard :: CellChar -> Board -> [String]
renderBoard chars board =
  let boardRows = toList board
      w = boardWidth board
      -- Double width for square cells + borders
      topBorder = replicate (w * 2 + 2) (borderChar chars)
      bottomBorder = topBorder
      renderRow row =
        borderChar chars : concatMap (cellToChar chars) row ++ [borderChar chars]
      cellToChar CellChar{aliveChar} Alive = [aliveChar, aliveChar]
      cellToChar CellChar{deadChar} Dead  = [deadChar, deadChar]
  in topBorder : map renderRow boardRows ++ [bottomBorder]

-- | Alternative render using Unicode half-blocks for true square cells.
-- Uses upper (▀) and lower (▄) half blocks to pack 2 rows into 1 terminal row.
renderBoardHalfBlock :: CellChar -> Board -> [String]
renderBoardHalfBlock chars board =
  let boardRows = toList board
      w = boardWidth board
      h = boardHeight board
      topBorder = "┌" ++ replicate (w * 2) '─' ++ "┐"
      bottomBorder = "└" ++ replicate (w * 2) '─' ++ "┘"
      -- Process pairs of rows
      renderRowPair (row1, row2) =
        "│" ++ concatMap (halfBlockPair chars) (zip row1 row2) ++ "│"
      halfBlockPair CellChar{aliveChar, deadChar} (c1, c2) =
        case (c1, c2) of
          (Alive, Alive) -> [aliveChar, aliveChar]  -- Full block ██
          (Alive, Dead)  -> [aliveChar, aliveChar]  -- Upper half ▀▀
          (Dead, Alive)  -> [aliveChar, aliveChar]  -- Lower half ▄▄ (visually similar)
          (Dead, Dead)   -> [deadChar, deadChar]    -- Empty
      -- Handle odd number of rows
      rowPairs = pairRows boardRows
      pairRows [] = []
      pairRows [r] = [(r, replicate w Dead)]
      pairRows (r1:r2:rs) = (r1, r2) : pairRows rs
  in topBorder : map renderRowPair rowPairs ++ [bottomBorder]

-- | Render a board with statistics.
renderBoardWithStats :: CellChar -> Board -> Maybe PopulationStats -> [String]
renderBoardWithStats chars board mStats =
  let boardLines = renderBoard chars board
      statsLines = case mStats of
        Nothing -> []
        Just stats -> ["", formatStats stats]
  in boardLines ++ statsLines

-- | Clear the terminal screen and move cursor to home position.
clearScreenAndHome :: IO ()
clearScreenAndHome = do
  putStr clearScreenCode
  putStr cursorHomeCode
  hFlush stdout

-- | Render a frame to the terminal with optional statistics.
renderFrame :: CellChar -> Board -> Maybe PopulationStats -> IO ()
renderFrame chars board mStats = do
  let lines = renderBoardWithStats chars board mStats
  clearScreenAndHome
  mapM_ putStrLn lines

-- | Animate a sequence of boards in the terminal.
animate :: Int -> CellChar -> [Board] -> [PopulationStats] -> IO ()
animate delayMs chars boards stats = do
  putStr hideCursorCode
  hFlush stdout
  mapM_ (\(board, stat) -> do
    renderFrame chars board (Just stat)
    threadDelay (delayMs * 1000)
    ) (zip boards stats)
  putStr showCursorCode
  hFlush stdout