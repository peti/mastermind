# Mastermind

[![hackage release](https://img.shields.io/hackage/v/mastermind.svg?label=hackage)](http://hackage.haskell.org/package/mastermind)
[![stackage LTS package](http://stackage.org/package/mastermind/badge/lts)](http://stackage.org/lts/package/mastermind)
[![stackage Nightly package](http://stackage.org/package/mastermind/badge/nightly)](http://stackage.org/nightly/package/mastermind)
[![CI Status](https://github.com/peti/mastermind/actions/workflows/haskell-ci.yml/badge.svg)](https://github.com/peti/mastermind/actions/workflows/haskell-ci.yml)

A terminal version of
[Mastermind](https://en.wikipedia.org/wiki/Mastermind_(board_game)) with
codes of distinct pegs, as in
[Bulls and Cows](https://en.wikipedia.org/wiki/Bulls_and_cows). Two
inference engines follow the game: one reasons the way a person would, the
other keeps every code that matches the scored guesses.

Execute `cabal run mastermind` to play the default game, and
`cabal run mastermind -- --help` for a summary of the options.

The manual page [mastermind.md](mastermind.md) describes the rules, all
command-line options, and the keys of the full-screen interface. To read it
with `man`, convert it with [pandoc](https://pandoc.org):

    pandoc -s -t man mastermind.md -o mastermind.6
    man ./mastermind.6
