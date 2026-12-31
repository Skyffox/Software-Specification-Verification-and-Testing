-- Practice for Lab 1: QuickCheck, induction and own versions of standard functions.
-- Run it with main. The first test is supposed to fail.
import Data.List
import Debug.Trace
import Test.QuickCheck

import Lab1

-- Proof by Induction (Fail)
-- The sum of the first n odd numbers: added up (sumOdds') and with the formula n^2 (sumOdds).
sumOdds' :: Integer -> Integer
sumOdds' n = sum [ 2*k - 1 | k <- [1..n] ]

sumOdds :: Integer -> Integer
sumOdds n = n^2

testSumOdds :: Integer -> Bool
testSumOdds n = sumOdds' n == sumOdds n

-- Works for every number, because the minus sign is removed first.
testSumOdds' :: Integer -> Bool
testSumOdds' n = let a = abs n in sumOdds' a == sumOdds a

-- The same, but trace prints every test value.
testSumOdds2' :: Integer -> Bool
testSumOdds2' n = trace ("\n" ++ show (abs n)) (let a = abs n in sumOdds' a == sumOdds a)

-- Proof by Induction (Success :D)
-- Generates only positive numbers, so that the precondition always holds.
genPositiveIntegers :: Gen Integer
genPositiveIntegers = abs <$> (arbitrary :: Gen Integer) `suchThat` (> 0)

-- The precondition as an implication: only n > 0 is checked.
testSumOddsAlt :: Integer -> Bool
testSumOddsAlt n = n>0 --> sumOdds' n == sumOdds n

-- Tests a whole list of numbers at once.
testSumOdds2 :: [Integer] -> Bool
testSumOdds2 = all (\x -> sumOdds' x == sumOdds x)

-- The same tests, but trace prints every test value.
testSumOdds4' :: [Integer] -> Bool
testSumOdds4' xs = trace ("\n" ++ show xs) (all (\x -> sumOdds' x == sumOdds x) xs)

testSumOdds3' :: Integer -> Bool
testSumOdds3' n = trace ("\n" ++ show n) (sumOdds' n == sumOdds n)

-- Generates lists without duplicates.
uniques :: Eq a => Gen a -> Gen [a]
uniques gen = nub <$> listOf gen

-- General Haskell Stuff
-- Own versions of length: with a list comprehension and with recursion.
length' :: [a] -> Integer
length' xs = sum [1 | _ <- xs]

length2' :: (Num b) => [a] -> b
length2' [] = 0
length2' (_:xs) = 1 + length2' xs

-- n! = 1 * 2 * ... * n. Never finishes for negative numbers.
factorial :: (Integral a) => a -> a
factorial 0 = 1
factorial n = n * factorial (n - 1)

-- Own version of take.
take' :: (Num i, Ord i) => i -> [a] -> [a]
take' n _
    | n <= 0   = []
take' _ []     = []
take' n (x:xs) = x : take' (n-1) xs

-- Own versions of filter: with recursion and with a fold.
filter' :: (a -> Bool) -> [a] -> [a]
filter' _ [] = []
filter' p (x:xs)
    | p x       = x : filter' p xs
    | otherwise = filter' p xs

filter'' :: (a -> Bool) -> [a] -> [a]
filter'' p = foldr (\x acc -> if p x then x : acc else acc) []

-- Own versions of map: with foldr and with foldl.
-- foldl is slower here, because ++ walks through the whole list every time.
map' :: (a -> b) -> [a] -> [b]
map' f xs = foldr (\x acc -> f x : acc) [] xs

map'' :: (a -> b) -> [a] -> [b]
map'' f xs = foldl (\acc x -> acc ++ [f x]) [] xs

-- Own version of function composition: first g, then f.
(.) :: (b -> c) -> (a -> b) -> a -> c
f . g = \x -> f (g x)

-- Own version of sum.
sum' :: (Num a) => [a] -> a
sum' = foldl (+) 0

-- All partial sums, from the left and from the right.
sumListL :: (Num a) => [a] -> [a]
sumListL = scanl (+) 0

sumListR :: (Num a) => [a] -> [a]
sumListR = scanr (+) 0

-- Examples
-- Example of pattern matching: everybody likes everyone, except that only Jack likes Jack.
likes :: Boy -> Boy -> Bool
likes Jack Jack = True
likes _ Jack    = False
likes _ _       = True

main :: IO ()
main = do
    putStrLn "== Proof induction (Fail) =="
    quickCheck testSumOdds

    putStrLn "\n== Proof induction (Success) =="
    quickCheck testSumOdds'
    quickCheck $ forAll (uniques genPositiveIntegers) testSumOdds2
    quickCheck $ forAll genPositiveIntegers testSumOdds
    quickCheck testSumOddsAlt

    putStrLn "\n== General Stuff =="
    putStrLn $ "Length [1,2,3]: " ++ show (length' [1,2,3])
    putStrLn $ "10 to 20 with filters: " ++ show [ x*2 | x <- [10..20], x /= 13, x /= 15, x /= 19]

    putStrLn $ "\nFactorial 5: " ++ show (factorial 5)

    putStrLn "\nDone :D"
