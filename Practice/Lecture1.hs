-- Lecture 1: infinite lists, prime numbers and a first QuickCheck test.
module Lecture1 where

import Data.List
import Test.QuickCheck

-- An infinitely long sentence. Use take to see the first part of it.
sentence = "Sentences can go " ++ onAndOn
onAndOn  = "on and " ++ onAndOn

-- An infinite list of sentences, each one " and on" longer than the previous one.
sentences = "Sentences can go on":
             map (++ " and on") sentences

-- Can n be divided by 3?
threefold :: Integer -> Bool
threefold n = rem n 3 == 0

-- All natural numbers that can be divided by 3 (infinite).
threefolds = filter threefold [0..]

-- The natural numbers (infinite).
nats = [0..]

-- Every number n has a larger number m, so there is no largest natural number (despite the name).
-- Never finishes, because nats is infinite.
existsLargestNatural = all (\ n -> any (\ m -> n < m) nats) nats

-- There is a number n that is not larger than any other number m, namely 0.
-- Never finishes either: all has to look at every m.
existsSmallestNatural = any (\ n -> all (\ m -> n <= m) nats) nats

-- "For all" and "there exists" with the list first, which reads more like logic.
forall' = flip all
exist  = flip any         

-- The same two statements, written with forall' and exist. These never finish either.
existsLargestNatural' = forall' nats (\ n -> exist nats (\ m -> n < m))

existsSmallestNatural' = exist nats (\ n -> forall' nats (\ m -> n <= m))

-- Own version of all, with recursion.
myall :: (a -> Bool) -> [a] -> Bool
myall p [] = True
myall p (x:xs) = p x && myall p xs

-- Turns a list into a property: is the element in the list?
list2p :: Eq a => [a] -> a -> Bool
list2p = flip elem

-- Test that myall gives the same result as all. Use it with quickCheck.
myallTest :: [Int] -> [Int] -> Bool
myallTest = \ ys xs -> let p = list2p ys in
  all p xs == myall p xs

-- Own version of all, with foldr.
myall' p = foldr (\ x b -> p x && b) True

-- The same test for myall'.
myallTest' :: [Int] -> [Int] -> Bool
myallTest' = \ ys xs -> let p = list2p ys in
  all p xs == myall' p xs

-- Does n divide m?
divide :: Integer -> Integer -> Bool
divide n m = rem m n == 0

-- Slow prime check: tries every number from 2 up to n-1.
isPrime :: Integer -> Bool
isPrime n = n > 1 && all (\ d -> not (divide d n)) [2..n-1]

-- Faster: only tries numbers up to the square root of n.
-- NOTE: it wrongly returns True for 1 and lower, because the check n > 1 is missing.
isPrime' :: Integer -> Bool
isPrime' n = all (\ x -> rem n x /= 0) xs
  where xs = takeWhile (\ y -> y^2 <= n) [2..]

-- Fastest: only tries the prime numbers up to the square root of n.
-- prime and primes use each other. This works because Haskell only computes what is needed.
prime :: Integer -> Bool
prime n = n > 1 && all (\ x -> rem n x /= 0) xs
  where xs = takeWhile (\ y -> y^2 <= n) primes

-- All prime numbers (infinite).
primes :: [Integer]
primes = 2 : filter prime [3..]

-- Keeps the first number and removes its multiples from the rest, repeatedly.
-- There is no case for the empty list, so it only works on infinite lists.
sieve :: [Integer] -> [Integer]
sieve (n:ns) = n : sieve (filter (\m -> rem m n /= 0) ns)

-- All prime numbers again, now made with the sieve.
eprimes = sieve [2..]

-- The smallest natural number with property p. Never finishes if there is none.
least :: (Integer -> Bool) -> Integer

least p = head (filter p nats)       

-- The same, but counting up from 0 with recursion.
least1 p = lst p 0
     where lst p n = if p n then n else lst p (n+1)

-- All neighbours in the list that differ by exactly 2.
dif2 :: [Integer] -> [(Integer,Integer)]
dif2 (p:q:rs) = if p + 2 == q then (p,q) : dif2 (q:rs)
                else dif2 (q:rs)

-- All twin primes, such as (3,5) and (5,7).
primePairs = dif2 primes

-- All groups of three neighbours where the first and the last differ by exactly 6.
dif6 :: [Integer] -> [(Integer,Integer,Integer)]
dif6 (p:q:r:ss) = if p + 6 == r then (p,q,r) : dif6 (q:r:ss)
                  else dif6 (q:r:ss)

-- Prime triples, such as (5,7,11).
primeTriples = dif6 primes

-- The first 100 prime triples.
sol = take 100 primeTriples

-- The first prime number that is n or larger.
nextPrime :: Integer -> Integer
nextPrime n = if prime n then n else nextPrime (n+1)

-- All p for which 2^p - 1 is a Mersenne prime. Gets slow very quickly.
mersenne :: [Integer]
mersenne = [ p | p <- primes, prime (2^p - 1) ]

-- All Pythagorean triples: x^2 + y^2 = z^2 with x < y (infinite).
pythTriples :: [(Integer,Integer,Integer)]
pythTriples = filter (\ (x,y,z) -> x^2 + y^2 == z^2)  
   [ (x,y,z) | z <- [1..], x <- [1..z], y <- [1..z], x < y  ]

-- The sums 0, 0+1, 0+1+2, ... up to k. seq1 adds the numbers, seq2 uses the formula n(n+1)/2.
seq1 k = map sum [ [1..n] | n <- [0..k] ]
seq2 k = map (\ n -> (n * (n+1)) `div` 2) [0..k]

-- Do both ways give the same list?
seq1seq2Test = \ n -> seq1 n == seq2 n 

-- The same two ways for a single sum from 0 to n.
f1, f2 :: Int -> Int
f1 = \ n -> sum [0..n]
f2 = \ n -> (n*(n+1)) `div` 2

-- Fails for negative numbers such as -2, because the formula only holds for n >= 0.
test1 = quickCheckResult (\n -> f1 n == f2 n)

-- Implication: "if p then q". Only False when p is True and q is False.
infix 1 --> 

(-->) :: Bool -> Bool -> Bool
p --> q = (not p) || q

-- The same test with the precondition n >= 0. This one passes.
test1' = quickCheckResult (\n -> n >= 0 --> f1 n == f2 n)
