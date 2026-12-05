{-# LANGUAGE RecordWildCards #-}

module Main where

import Types
import Board
import Patterns
import Evolution
import Statistics
import Render
import System.Environment (getArgs)
import System.Exit (exitSuccess, exitFailure)
import Control.Monad (when)

-- | Main entry point.
main :: IO ()
main = do
  args <- getArgs
  config <- parseArgs args defaultConfig
  runSimulation config

-- | Parse command line arguments.
parseArgs :: [String] -> Config -> IO Config
parseArgs [] config = return config
parseArgs ("--help":_) _ = showHelp >> exitSuccess
parseArgs ("-h":_) _ = showHelp >> exitSuccess
parseArgs ("--width":w:rest) config = parseArgs rest config { cfgDimensions = (cfgDimensions config) { width = read w } }
parseArgs ("-w":w:rest) config = parseArgs rest config { cfgDimensions = (cfgDimensions config) { width = read w } }
parseArgs ("--height":h:rest) config = parseArgs rest config { cfgDimensions = (cfgDimensions config) { height = read h } }
parseArgs ("--generations":g:rest) config = parseArgs rest config { cfgGenerations = read g }
parseArgs ("-g":g:rest) config = parseArgs rest config { cfgGenerations = read g }
parseArgs ("--delay":d:rest) config = parseArgs rest config { cfgDelayMs = read d }
parseArgs ("-d":d:rest) config = parseArgs rest config { cfgDelayMs = read d }
parseArgs ("--pattern":p:rest) config = parseArgs rest config { cfgPattern = parsePattern p }
parseArgs ("-p":p:rest) config = parseArgs rest config { cfgPattern = parsePattern p }
parseArgs ("--no-stats":rest) config = parseArgs rest config { cfgShowStats = False }
parseArgs ("--no-color":rest) config = parseArgs rest config { cfgColorMode = ColorOff }
parseArgs ("--color":rest) config = parseArgs rest config { cfgColorMode = ColorOn }
parseArgs ("--half-blocks":rest) config = parseArgs rest config { cfgRenderMode = HalfBlocks }
parseArgs ("--square-cells":rest) config = parseArgs rest config { cfgRenderMode = SquareCells }
parseArgs (arg:_) _ = putStrLn ("Unknown argument: " ++ arg) >> showHelp >> exitFailure

-- | Parse pattern name.
parsePattern :: String -> Pattern
parsePattern "glider"    = Glider
parsePattern "blinker"   = Blinker
parsePattern "pulsar"    = Pulsar
parsePattern ('r':'a':'n':'d':'o':'m':':':density) =
  RandomPattern (read density)
parsePattern "random"    = RandomPattern 0.3
parsePattern _           = Glider

-- | Show help message.
showHelp :: IO ()
showHelp = putStrLn $
  "Conway's Game of Life Simulator\n" ++
  "\nUsage: conway-life [OPTIONS]\n" ++
  "\nOptions:\n" ++
  "  -w, --width WIDTH       Board width (default: 40)\n" ++
  "  --height HEIGHT         Board height (default: 20)\n" ++
  "  -g, --generations N     Number of generations (default: 100)\n" ++
  "  -d, --delay MS          Delay between generations in ms (default: 100)\n" ++
  "  -p, --pattern PATTERN   Initial pattern: glider, blinker, pulsar, random[:density] (default: glider)\n" ++
  "  --no-stats              Disable population statistics display\n" ++
  "  --color                 Enable ANSI colors (default: auto)\n" ++
  "  --no-color              Disable ANSI colors\n" ++
  "  --half-blocks           Use Unicode half-blocks for true square cells\n" ++
  "  --square-cells          Use double-wide ASCII cells (default)\n" ++
  "  -h, --help              Show this help message\n" ++
  "\nExamples:\n" ++
  "  conway-life --pattern blinker --generations 50\n" ++
  "  conway-life -w 80 -h 40 -p random:0.4 -g 200 -d 50\n" ++
  "  conway-life --half-blocks --color --pattern pulsar -g 20\n"

-- | Run the simulation with given configuration.
runSimulation :: Config -> IO ()
runSimulation Config{..} = do
  -- Create initial board
  initialBoard <- case cfgPattern of
    RandomPattern density -> randomBoard cfgDimensions density
    _ -> return $ placePattern (emptyBoard cfgDimensions) cfgPattern

  -- Generate all generations (lazy infinite list, but we take only what we need)
  let allGenerations = evolve cfgGenerations initialBoard
      allStats = statsHistory allGenerations

  -- Select color config
  let colorCfg = case cfgColorMode of
        ColorOn  -> defaultColorConfig
        ColorOff -> noColorConfig
        ColorAuto -> defaultColorConfig  -- Assume modern terminal supports color

  -- Animate
  let useHalfBlocks = cfgRenderMode == HalfBlocks
      cellChar = if useHalfBlocks then halfBlockCellChar else squareCellChar
  animate cfgDelayMs colorCfg cellChar allGenerations allStats useHalfBlocks

  -- Show final statistics
  when cfgShowStats $ do
    putStrLn "\n=== Simulation Complete ==="
    let finalStats = last allStats
    putStrLn $ formatStats finalStats
    putStrLn $ "Total generations simulated: " ++ show cfgGenerations