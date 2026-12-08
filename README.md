# Mastermind

[![hackage release](https://img.shields.io/hackage/v/mastermind.svg?label=hackage)](http://hackage.haskell.org/package/mastermind)
[![stackage LTS package](http://stackage.org/package/mastermind/badge/lts)](http://stackage.org/lts/package/mastermind)
[![stackage Nightly package](http://stackage.org/package/mastermind/badge/nightly)](http://stackage.org/nightly/package/mastermind)
[![CI Status](https://github.com/peti/mastermind/actions/workflows/haskell-ci.yml/badge.svg)](https://github.com/peti/mastermind/actions/workflows/haskell-ci.yml)

Execute `cabal run mastermind` to play this game. The default game uses five
positions and the alphabet `0123456789`. For a custom game, run
`cabal run mastermind -- --alphabet=ABCDEF --positions=4 ABDF`. The alphabet
must contain distinct alphanumeric characters, and the number of positions
must be between one and the size of the alphabet. Omit the final code to
generate a random secret.

In the terminal, press **Ctrl-T** to switch between **Human Inference**
and **Exhaustive Search**. Use `--inference=computer` to open Exhaustive Search
by default for that game, or `--inference=human` to open Human Inference.
Both views use the same scored guesses. Press **Ctrl-V** to switch between possible
pegs by position and the union of possible colors.
**Ctrl-G** fills in a guess from the active view. In Exhaustive Search, it picks
a random code that matches all scored guesses. **Tab** fills in any empty
positions that have only one possible peg in the live grid. Press **Tab** twice
in a row to randomly fill the remaining positions, keeping the pegs already
entered.

Press **Ctrl-O** to show or hide excluded pegs in the terminal history. Hiding is
enabled by default (`--hide=yes`). Use `--hide=no` to start with full guesses.
The printed history always shows full guesses.

Use `--automatic=colors` to let the selected inference engine guess until it
knows all the colors in the secret, or `--automatic=all` to let it solve the whole code.
`--auto` is a synonym for `--automatic`.
