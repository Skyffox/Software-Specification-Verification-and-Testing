# SSVT

Haskell lab work and practice code for the course *Software
Specification, Verification and Testing* (SSVT, Master Software Engineering, University of
Amsterdam, 2020-2021), made by lab group 11: Joey Lai, Julius Wagt, Niels Zwemmer and
Xavier van Dommelen.

The labs cover property-based testing with QuickCheck, propositional logic, sets and
relations, primality testing and RSA, and model-based testing with labelled transition
systems. Each lab has functions named `exercise1`, `exercise2`, ... that print an
explanation and run the matching tests.

## Requirements

| What | Version | Needed for |
| --- | --- | --- |
| [GHC](https://www.haskell.org/ghcup/) (includes `ghci`) | tested with 9.6.7 | everything |
| [cabal](https://www.haskell.org/ghcup/) | 3.x, tested with 3.10.3 | installing the libraries |
| QuickCheck | 2.14 or newer (below 3) | all labs |
| random | 1.2 or 1.3 | all labs |
| criterion | 1.5 or 1.6 | only the Lab 5 benchmark |
| [HLint](https://github.com/ndmitchell/hlint) | tested with 3.10 | optional, linting |

The easiest way to get GHC and cabal is [GHCup](https://www.haskell.org/ghcup/).

## How to run

Run all commands from this folder.

### A lab

```
cabal update
cabal repl lab2
```

This opens `ghci` with the lab loaded. Type `main` to run all exercises, or run just one:

```
ghci> exercise2
```

Use `:quit` to leave. The labs are called `lab1` to `lab6`.

With `cabal run lab2` you compile and run a lab in one go, which is faster for the heavy
exercises. On managed Windows laptops this can fail with "permission denied", because
Microsoft Defender may block newly built programs. `cabal repl` keeps working there.

### Any other file

Install the libraries for this folder once:

```
cabal install --lib --package-env . QuickCheck random
```

Then go to the folder of the file and open it with `ghci`:

```
cd Practice
ghci Main.hs
```

Start `ghci` in the file's own folder. Files with the same name, such as `Lab1.hs`,
exist in several folders and import the modules next to them.

### Good to know

- **Slow parts.** The `bonus` functions solve Project Euler problems and can take minutes. The
  one in Lab 1 takes hours, so `main` skips it.
  `exercise7` of Lab 5 (RSA with very large primes) takes about five minutes in `ghci`.
- **Special characters.** If `ghci` stops with `invalid argument` on Windows, run
  `chcp 65001` first to switch the terminal to UTF-8.
- **Benchmark.** `cabal run lab5-bench -- --output Lab5.html` recreates the performance
  report of Lab 5.
- **Linting.** `hlint .` checks the code with the settings in `.hlint.yaml`.

## Project layout

```
SSVT/
|-- ssvt.cabal            Libraries and runnable labs
|-- .hlint.yaml           Linter settings
|-- Practice/             Lecture code and practice exercises
`-- ssvt-labgroup-11/     Git repository with the labs
    |-- Lab1/             Induction, primes, credit card checks
    |-- Lab2/             Triangles, permutations, ROT13, IBAN
    |-- Lab3/             Propositional logic and conjunctive normal form
    |-- Lab4/             Sets, relations and closures
    |-- Lab5/             Primality tests and RSA, with a benchmark in Bench.hs
    `-- Lab6LTS/          Labelled transition systems
```

`Lecture1.hs` to `Lecture5.hs`, `SetOrd.hs` and `LTS.hs` were handed out by the course.
Some folders hold their own copy, with small differences, so they are not merged.
