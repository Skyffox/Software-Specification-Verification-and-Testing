-- Criterion benchmark for exercise 1 of Lab5: expM (naive) versus exM (fast).
--
-- Recreate Lab5.html from the project root with:
--   cabal run lab5-bench -- --output Lab5.html
module Main where

import Criterion.Main

import Lecture5

main :: IO ()
main = defaultMain
    [ bgroup "Performance"
        [ bench "expM 45987^341234 mod 3803" $ whnf (expM 45987 341234) 3803
        , bench "exM 45987^341234 mod 3803" $ whnf (exM 45987 341234) 3803
        , bench "expM 45987^887264 mod 4832" $ whnf (expM 45987 887264) 4832
        , bench "exM 45987^887264 mod 4832" $ whnf (exM 45987 887264) 4832
        , bench "exM with much larger numbers" $ whnf (exM 40849302794 2333334123434134) 38029489032
        ]
    ]
