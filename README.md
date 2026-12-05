# Conway's Game of Life Simulator

A Haskell implementation of Conway's Game of Life cellular automaton, demonstrating functional programming concepts including algebraic data types, type classes, referential transparency, higher-order functions, lazy evaluation, and more.

## Features

- **Classic patterns**: Glider, Blinker, Pulsar
- **Random initialization** with configurable density
- **Toroidal (wrap-around) board** - patterns don't die at edges
- **Real-time ASCII animation** in terminal
- **Population statistics** per generation
- **Two rendering modes**:
  - Square cells (2 chars wide, default)
  - Half-block mode (Unicode ▀▄, true squares, 2x density)
- **ANSI colors** (green alive, gray dead, cyan borders, yellow stats)
- **Configurable** board size, generations, delay, pattern

## Requirements

- **GHC** 9.0+ (tested with 9.10.3)
- **Cabal** 3.6+ (for building)
- **Terminal with ANSI support** (most modern terminals: Windows Terminal, ConEmu, mintty, Linux/macOS terminals)

## Installation

```bash
# Clone and build
git clone "https://github.com/Abner-Abreu/Conway-s-Game-of-Life-Simulator.git"
cd Conway-s-Game-of-Life-Simulator
cabal build

# Run executable
cabal run conway-life -- --help
```

Or run directly after building:

```bash
./dist-newstyle/build/x86_64-windows/ghc-9.10.3/conway-life-0.1.0.0/x/conway-life/build/conway-life/conway-life.exe --help
```

## Usage

```bash
conway-life [OPTIONS]
```

### Options

| Option | Short | Default | Description |
| -------- | ------- | --------- | ------------- |
| `--width` | `-w` | 40 | Board width (columns) |
| `--height` | | 20 | Board height (rows) |
| `--generations` | `-g` | 100 | Number of generations to simulate |
| `--delay` | `-d` | 100 | Delay between generations (milliseconds) |
| `--pattern` | `-p` | glider | Initial pattern (see below) |
| `--no-stats` | | | Disable population statistics display |
| `--color` | | auto | Force enable ANSI colors |
| `--no-color` | | | Force disable ANSI colors |
| `--half-blocks` | | | Use Unicode half-blocks (true squares) |
| `--square-cells` | | default | Use double-wide ASCII cells (██) |
| `--help` | `-h` | | Show help message |

### Patterns

| Pattern | Description | Behavior |
| --------- | ------------- | ---------- |
| `glider` | 5-cell spaceship | Moves diagonally forever |
| `blinker` | 3-cell line | Oscillates horizontally/vertically (period 2) |
| `pulsar` | 48-cell complex | Period-3 oscillator, symmetric |
| `random[:density]` | Random cells | Chaos that stabilizes into still lifes/oscillators |

Density for random: `0.0` (empty) to `1.0` (full). Default: `0.3`

## Examples

```bash
# Default: glider on 40x20 board
conway-life

# Blinker oscillator
conway-life --pattern blinker --generations 20

# Pulsar (period-3 oscillator)
conway-life --pattern pulsar --generations 15 --delay 200

# Random soup (30% density)
conway-life --pattern random:0.3 --generations 100

# Large board with half-block rendering (true squares)
conway-life --half-blocks -w 120 -h 60 --pattern random:0.4 -g 200 -d 50

# No colors (for piping/recording)
conway-life --no-color --pattern glider -g 50

# Fast glider
conway-life -p glider -g 100 -d 50
```

## Controls

The simulation runs automatically. Press **Ctrl+C** to stop early.

## Implementation Highlights

- **Algebraic Data Types**: `Cell`, `Pattern`, `Board`, `Config`, `RenderMode`, `ColorMode`
- **Type Classes**: `Eq`, `Show`, `Ord`, `Enum`, `Num`, `Generic` derivations
- **Referential Transparency**: All evolution functions are pure
- **Higher-Order Functions**: `map`, `foldr`, `zipWith`, `iterate` throughout
- **Lazy Evaluation**: Infinite generation list via `iterate nextGeneration`
- **Function Composition**: `evolve n = take (n+1) . generations`
- **No External Dependencies**: Only `base`, `time`, `random` packages

## Project Structure

```bash
src/
├── Types.hs         # Core data types & configuration
├── Board.hs         # Board operations (toroidal access, neighbors)
├── Patterns.hs      # Classic patterns + random generation
├── Evolution.hs     # Conway rules, nextGeneration, iterate
├── Statistics.hs    # Population stats computation
├── Render.hs        # ANSI rendering (square + half-block modes)
└── Main.hs          # CLI parsing & simulation orchestration
```

## License

MIT License - see LICENSE file for details.
