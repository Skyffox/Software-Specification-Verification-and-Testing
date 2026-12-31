-- Lecture 2: random test data, Hoare tests (precondition and postcondition), invariants and
-- comparing the strength of properties.
module Lecture2

where 

import System.Random
import Test.QuickCheck

-- A random number from 0 up to n.
getRandomInt :: Int -> IO Int
getRandomInt n = getStdRandom (randomR (0,n))

-- A random number from -n up to n.
getRandomInt' n = getStdRandom (randomR (-n,n))

-- Returns x or -x, each with a chance of 50%.
randomFlip :: Int -> IO Int
randomFlip x = do 
   b <- getRandomInt 1
   if b==0 then return x else return (-x)

-- A random list of at most 10 numbers. The limit k is random too, at most 20.
genIntList :: IO [Int]
genIntList = do 
  k <- getRandomInt 20
  n <- getRandomInt 10
  getIntL k n

-- A list of n random numbers from -k up to k.
getIntL :: Int -> Int -> IO [Int]
getIntL _ 0 = return []
getIntL k n = do 
   x <-  getRandomInt k
   y <- randomFlip x
   xs <- getIntL k (n-1)
   return (y:xs)

-- The same two functions, but with getRandomInt' instead of flipping the sign.
genIntList' :: IO [Int]
genIntList' = do
  k <- getRandomInt 20
  n <- getRandomInt 10
  getIntL' k n

getIntL' :: Int -> Int -> IO [Int]
getIntL' _ 0 = return []
getIntL' k n = do
   x <-  getRandomInt' k
   xs <- getIntL' k (n-1)
   return (x:xs)

-- Sorts a list. Equal numbers are all kept.
quicksort :: Ord a => [a] -> [a]  
quicksort [] = []  
quicksort (x:xs) = 
   quicksort [ a | a <- xs, a <= x ]  
   ++ [x]
   ++ quicksort [ a | a <- xs, a > x ]

-- A property that always holds.
isTrue :: a -> Bool
isTrue _ = True

-- Is the list sorted from low to high?
prop_ordered :: Ord a => [a] -> Bool
prop_ordered [] = True
prop_ordered (x:xs) = all (>= x) xs && prop_ordered xs

-- Tests function f on random lists. The relation r must hold between input and output.
-- Counts from k up to n, so testR 1 100 does 99 tests, although it prints 100.
-- Stops with an error at the first failure.
testR :: Int -> Int -> ([Int] -> [Int])
                    -> ([Int] -> [Int] -> Bool) -> IO ()
testR k n f r = if k == n then print (show n ++ " tests passed")
                else do
                  xs <- genIntList
                  if r xs (f xs) then
                    do print ("pass on: " ++ show xs)
                       testR (k+1) n f r
                  else error ("failed test on: " ++ show xs)

-- Tests only a property of the output, the postcondition.
testPost :: ([Int] -> [Int]) -> ([Int] -> Bool) -> IO ()
testPost f p = testR 1 100 f (\_ -> p)

-- The same two functions, but with lists from genIntList'.
testR' :: Int -> Int -> ([Int] -> [Int])
                    -> ([Int] -> [Int] -> Bool) -> IO ()
testR' k n f r = if k == n then print (show n ++ " tests passed")
                else do
                  xs <- genIntList'
                  if r xs (f xs) then
                    do print ("pass on: " ++ show xs)
                       testR' (k+1) n f r
                  else error ("failed test on: " ++ show xs)

testPost' :: ([Int] -> [Int]) -> ([Int] -> Bool) -> IO ()
testPost' f p = testR' 1 100 f (\_ -> p)

-- Quicksort with a mistake: it uses < instead of <=, so duplicates disappear.
-- testRl quicksrt samelength finds this mistake.
quicksrt :: Ord a => [a] -> [a]  
quicksrt [] = []  
quicksrt (x:xs) = 
   quicksrt [ a | a <- xs, a < x ]  
   ++ [x]
   ++ quicksrt [ a | a <- xs, a > x ]

-- Do both lists have the same length?
samelength :: [Int] -> [Int] -> Bool
samelength xs ys = length xs == length ys

-- Tests a relation between the input and the output.
testRl :: ([Int] -> [Int]) -> ([Int] -> [Int] -> Bool) -> IO ()
testRl f r = testR 1 100 f r

testRl' :: ([Int] -> [Int]) -> ([Int] -> [Int] -> Bool) -> IO ()
testRl' f r = testR' 1 100 f r

-- Implication: "if p then q". Only False when p is True and q is False.
infix 1 --> 

(-->) :: Bool -> Bool -> Bool
p --> q = (not p) || q

-- "For all" with the list first, which reads more like logic.
forall' :: [a] -> (a -> Bool) -> Bool
forall' = flip all

-- Hoare test: if the precondition holds before f, the postcondition must hold after f.
hoareTest :: (a -> Bool) -> (a -> a) -> (a -> Bool) -> [a] -> Bool
hoareTest precondition f postcondition =
    all (\x -> precondition x --> postcondition (f x))

-- The same, but also returns which part of the test cases met the precondition.
-- When this is low, the test says little.
hoareTestR ::  Fractional t =>
               (a -> Bool)
               -> (a -> a) -> (a -> Bool) -> [a] -> (Bool,t)
hoareTestR precond f postcond testcases = let
       a = fromIntegral (length $ filter precond testcases)
       b = fromIntegral (length testcases)
     in 
       (all (\x ->
         precond x --> postcond (f x)) testcases,a/b)

-- Test that a property stays true: if it holds before f, it also holds after f.
invarTest :: (a -> Bool) -> (a -> a) -> [a] -> Bool
invarTest invar f = hoareTest invar f invar             

-- The same, with the part of the test cases that met the property.
invarTestR ::  Fractional t =>
               (a -> Bool) -> (a -> a) -> [a] -> (Bool,t)
invarTestR invar f = hoareTestR invar f invar             

-- The sum from 0 to n: added up (f1) and with the formula (f2).
f1,f2 :: Int -> Int 
f1 = \n -> sum [0..n]
f2 = \n -> (n*(n+1)) `div` 2

-- Tests that both are equal for n >= 0 and prints every test case.
test = verboseCheck (\n -> n >= 0 ==> f1 n == f2 n)

-- 0 for even numbers, 1 for odd numbers.
parity n = mod n 2    

-- Are both numbers even, or both odd?
parity' m n = parity m == parity n

-- Does the relation spec hold between every input and its output?
testRel :: (a -> a -> Bool) -> (a -> a) -> [a] -> Bool
testRel spec f = all (\x -> spec x (f x))

-- Does specf give the same value before and after f?
testInvar :: Eq b => (a -> b) -> (a -> a) -> [a] -> Bool
testInvar specf = testRel (\ x y -> specf x == specf y)

-- p is stronger than q if every x with property p also has property q.
-- Only checked for the values in the list.
stronger, weaker :: [a] -> 
       (a -> Bool) -> (a -> Bool) -> Bool
stronger xs p q = forall' xs (\ x -> p x --> q x)
weaker   xs p q = stronger xs q p 

-- The opposite of a property.
neg :: (a -> Bool) -> a -> Bool
neg p = \ x -> not (p x)

-- Combine two properties with "and" and "or".
infixl 2 .&&. 
infixl 2 .||.

(.&&.) :: (a -> Bool) -> (a -> Bool) -> a -> Bool
p .&&. q = \ x -> p x && q x 

(.||.) :: (a -> Bool) -> (a -> Bool) -> a -> Bool
p .||. q = \ x -> p x || q x

-- Compares the strength of two properties for the values in the list.
compar :: [a] -> (a -> Bool) -> (a -> Bool) -> String
compar xs p q = let pq = stronger xs p q 
                    qp = stronger xs q p 
                in 
                  if pq && qp then "equivalent"
                  else if pq  then "stronger"
                  else if qp  then "weaker"
                  else             "incomparable"

-- Function composition from left to right: first f, then g.
infixl 2 #

(#) :: (a -> b) -> (b -> c) -> (a -> c)
(#) = flip (.)
