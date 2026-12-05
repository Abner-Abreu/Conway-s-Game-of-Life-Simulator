{-# LANGUAGE NamedFieldPuns #-}

module Render
  ( renderBoard
  , renderBoardWithStats
  , renderFrame
  , animate
  , CellChar(..)
  , defaultCellChar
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

-- | Default ASCII characters for rendering.
defaultCellChar :: CellChar
defaultCellChar = CellChar '█' ' ' '·'

-- | Render a board as a list of strings (one per row).
renderBoard :: CellChar -> Board -> [String]
renderBoard chars board =
  let boardRows = toList board
      w = boardWidth board
      topBorder = replicate (w + 2) (borderChar chars)
      bottomBorder = topBorder
      renderRow row =
        borderChar chars : map (cellToChar chars) row ++ [borderChar chars]
      cellToChar CellChar{aliveChar} Alive = aliveChar
      cellToChar CellChar{deadChar} Dead  = deadChar
  in topBorder : map renderRow boardRows ++ [bottomBorder]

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