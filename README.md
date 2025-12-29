# HackerRank Solutions in Haskell

This repository contains my solutions to various challenges on [HackerRank](https://www.hackerrank.com/), implemented in **Haskell**.

## Project Structure

The solutions are organized into directories corresponding to the HackerRank domains:

- **Interview Preparation Kit**: Solutions for the Interview Preparation Kit challenges.
  - `0-warmup`: Warm-up challenges.
  - `1-arrays`: Array manipulation challenges.
- **Problem Solving**: Solutions for the Problem Solving domain.
  - `0-solve-me-first`: Introduction challenges.
  - `1-simple-array-sum`: Basic array challenges.
  - ... and more.

Each challenge directory typically contains a `.hs` file with the Haskell solution.

## How to Run

To run a solution, you can use `runghc` or compile it with `ghc`.

### Using `runghc`

```bash
runghc path/to/solution.hs
```

### Compiling with `ghc`

```bash
ghc -o solution path/to/solution.hs
./solution
```

## Development Environment (Nix)

This project includes a `flake.nix` file to provide a reproducible development environment with all necessary dependencies (GHC, Language Server, etc.).

To enter the development shell:

```bash
nix develop
```

This shell includes:

- GHC 9.6
- Haskell Language Server (HLS)
- Cabal
- Formatting and dev tools (ormolu, ghcid, ghciwatch)

## Prerequisites

- [GHC (Glasgow Haskell Compiler)](https://www.haskell.org/ghc/)

## License

This project is for educational purposes.
