-- Lecture 5: prime numbers, primality tests, trees and cryptography (Diffie-Hellman and RSA).
module Lecture5

where 

import System.Random

-- The prime factors of a number, by trying every number from 2.
factorsNaive :: Integer -> [Integer]
factorsNaive n0 = factors' n0 2 where 
  factors' 1 _ = []
  factors' n m 
    | n `mod` m == 0 = m : factors' (n `div` m) m
    | otherwise      =     factors' n (m+1)

-- The same, but only tries prime numbers up to the square root.
factors :: Integer -> [Integer]
factors n0 = let
   ps0 = takeWhile (\ m -> m^2 <= n0) primes
 in factors' n0 ps0 where 
   factors' 1 _  = []
   factors' n [] = [n]
   factors' n (p:ps) 
    | n `mod` p == 0 = p: factors' (n `div` p) (p:ps)
    | otherwise      =    factors' n ps

-- A number is prime if it is its own only prime factor.
prime :: Integer -> Bool
prime n = factors n == [n]

-- All prime numbers (infinite).
primes :: [Integer]
primes = 2 : filter prime [3..]

-- The first 25 Mersenne primes.
mers :: Integer -> Integer
mers 1  = 2^2-1;    mers 2  = 2^3-1;     mers 3  = 2^5-1
mers 4  = 2^7-1;    mers 5  = 2^13-1;    mers 6  = 2^17-1
mers 7  = 2^19-1;   mers 8  = 2^31-1;    mers 9  = 2^61-1
mers 10 = 2^89-1;   mers 11 = 2^107-1;   mers 12 = 2^127-1
mers 13 = 2^521-1;  mers 14 = 2^607-1;   mers 15 = 2^1279-1
mers 16 = 2^2203-1; mers 17 = 2^2281-1;  mers 18 = 2^3217-1
mers 19 = 2^4253-1; mers 20 = 2^4423-1;  mers 21 = 2^9689-1
mers 22 = 2^9941-1; mers 23 = 2^11213-1; mers 24 = 2^19937-1
mers 25 = 2^21701-1;
mers _  = undefined

-- Converts a list of binary digits to a number: [1,0,1] is 5.
bin2int :: [Int] -> Int
bin2int = bin . reverse where
  bin []  = 0
  bin [0] = 0
  bin [1] = 1
  bin (0:bs) = 2 * bin bs
  bin (1:bs) = 2 * bin bs + 1
  bin _      = error "not a binary digit list"

-- Addition and multiplication modulo the third number.
addM :: Integer -> Integer -> Integer -> Integer
addM x y = rem (x+y)

multM :: Integer -> Integer -> Integer -> Integer
multM x y = rem (x*y) 

-- The inverse of x modulo n: the number i for which x*i mod n is 1.
-- Only exists if x and n are coprime, otherwise it stops with an error.
invM :: Integer -> Integer -> Integer
invM x n = let 
   (u,v) = fctGcd x n
   copr  = x*u + v*n == 1
   i     = if signum u == 1 then u else u + n  
 in 
   if copr then i else error "no inverse"

-- Greatest common divisor (Euclid's algorithm).
fGcd :: Integer -> Integer -> Integer
fGcd a b = if b == 0 then a
                     else fGcd b (rem a b)

-- Extended version: returns x and y for which a*x + b*y is the greatest common divisor.
fctGcd :: Integer -> Integer -> (Integer,Integer) 
fctGcd a b = 
  if b == 0 
  then (1,0) 
  else 
     let 
       (q,r) = quotRem a b
       (s,t) = fctGcd b r 
     in (t, s - q*t)

-- Two numbers are coprime if their greatest common divisor is 1. Two ways to check this.
coprime :: Integer -> Integer -> Bool
coprime n m = fGcd n m == 1

coprime' :: Integer -> Integer -> Bool
coprime' n m = let (x,y) = fctGcd n m
               in x*n + y*m == 1

-- A tree with a value and any number of branches.
data Tree a = T a [Tree a] deriving (Eq,Ord,Show)

-- Builds a tree from a start value. step gives the values of the branches.
grow :: (node -> [node]) -> node -> Tree node

grow step seed = T seed (map (grow step) (step seed))

-- Cuts off a tree at depth n. Useful for infinite trees.
takeT :: Int -> Tree a -> Tree a

takeT 0 (T x _) = T x []
takeT n (T x ts) = T x (map (takeT (n-1)) ts)

-- An infinite tree with all pairs of coprime numbers.
coprimeT :: Tree (Integer,Integer)
coprimeT = grow f (1,1) 

-- From one coprime pair to the next two.
f :: (Integer,Integer) -> [(Integer,Integer)]
f (n,m) = [(n+m,m),(n,n+m)]

-- All pairs (x,y) with x not larger than y (infinite).
pairs :: [(Integer,Integer)]
pairs = concatMap (\ n -> zip [1..n] (repeat n)) [1..]

-- The pairs that are coprime (infinite).
coprimes :: [(Integer,Integer)]
coprimes = filter (uncurry coprime) pairs

-- x to the power y, modulo the third number. Slow, because it calculates x^y completely first.
expM ::  Integer -> Integer -> Integer -> Integer
expM x y = rem (x^y)

-- Exercise of Lab 5: this must become a fast version. For now it is the same as expM.
exM :: Integer -> Integer -> Integer -> Integer
exM = expM -- to be replaced by a fast version

-- Fermat's primality test with one random number. A prime always passes, but some
-- other numbers can pass as well.
primeTestF :: Integer -> IO Bool
primeTestF n = do 
   a <- randomRIO (2, n-1) :: IO Integer
   return (exM a (n-1) n == 1)

-- The same test with k random numbers, which makes a wrong answer less likely.
primeTestsF :: Int -> Integer -> IO Bool
primeTestsF k n = do
 as <- sequence $ fmap (\_-> randomRIO (2,n-1)) [1..k]
 return (all (\ a -> exM a (n-1) n == 1) as)

-- Writes a number as 2^m * s with s odd, and returns (m,s).
decomp :: Integer -> (Integer,Integer)
decomp n0 = decomp' (0,n0) where
  decomp' = until (odd.snd) (\ (m,n) -> (m+1,div n 2))

-- Does x prove that n is not a prime? Part of the Miller-Rabin test.
mrComposite :: Integer -> Integer -> Bool
mrComposite x n = let
    (r,s) = decomp (n-1)
    fs     = takeWhile (/= 1) 
       (map (\ j -> exM x (2^j*s) n)  [0..r])
  in 
    exM x s n /= 1 && last fs /= (n-1)

-- Miller-Rabin primality test with k random numbers. More reliable than Fermat's test.
primeMR :: Int -> Integer -> IO Bool
primeMR _ 2 = return True
primeMR 0 _ = return True
primeMR k n = do 
    a <- randomRIO (2, n-1) :: IO Integer
    if exM a (n-1) n /= 1 || mrComposite a n
    then return False else primeMR (k-1) n

-- Exercise of Lab 5: must become the list of all numbers that are not prime.
-- Stops with an error for now.
composites :: [Integer]
composites = error "not yet implemented"

-- Diffie-Hellman: encodes message m with the shared key k, modulo prime p.
encodeDH :: Integer -> Integer -> Integer -> Integer
encodeDH p k m = m*k `mod` p

-- Decodes c. ga is the public number of the other person and b is your own secret number.
decodeDH :: Integer -> Integer -> Integer -> Integer -> Integer
decodeDH p ga b c = let 
    gab' = exM ga ((p-1)-b) p 
  in 
    rem (c*gab') p

-- Encodes m by raising it to the power e modulo p. e is the first number from k that
-- is coprime with p-1.
encode :: Integer -> Integer -> Integer -> Integer
encode p k m = let 
   p' = p-1
   e  = head [ x | x <- [k..], gcd x p' == 1 ]
 in 
   exM m e p

-- Decodes with the inverse of e modulo p-1.
decode :: Integer -> Integer -> Integer -> Integer
decode p k m = let 
   p' = p-1
   e  = head [ x | x <- [k..], gcd x p' == 1 ]
   d  = invM e p' 
 in 
   exM m d p

-- encode and decode with the fixed values at the end of this file.
cipher :: Integer -> Integer
cipher = encode secret bound

decipher :: Integer -> Integer
decipher = decode secret bound

-- Euler's totient: how many numbers from 1 to n are coprime with n. Slow for large n.
totient :: Integer -> Integer
totient n = toInteger $ length [ k | k <- [1..n], gcd k n == 1 ]

-- The totient of p*q when p and q are different primes. Much faster.
phi :: Integer -> Integer -> Integer
phi p q = (p - 1) * (q - 1)

-- The first number from 3 that is coprime with phi p q. Used as public exponent e.
select :: Integer -> Integer -> Integer
select p q = let
   t = phi p q 
 in
   head [ x | x <- [3..], gcd x t == 1 ]

-- The public RSA key (e,n) for the primes p and q.
rsaPublic :: Integer -> Integer -> (Integer,Integer)
rsaPublic p q = let
    e = select p q
  in
    (e,p*q)

-- The private RSA key (d,n). d is the inverse of e.
rsaPrivate ::  Integer -> Integer -> (Integer,Integer)
rsaPrivate p q = let 
   e = select p q
   t = phi p q 
   d = invM e t
  in 
   (d,p*q)

-- Encodes a message with a key. The message must be smaller than n.
rsaEncode :: (Integer,Integer) -> Integer -> Integer 
rsaEncode (e,n) m =  exM m e n

-- Decoding is the same calculation, but with the other key.
rsaDecode :: (Integer,Integer) -> Integer -> Integer 
rsaDecode = rsaEncode                              

-- Easy to calculate, but hard to undo without the private key.
trapdoor :: (Integer,Integer) -> Integer -> Integer
trapdoor = rsaEncode 

-- The prime and the start value for the key that cipher and decipher use.
secret, bound :: Integer                
secret = mers 18
bound  = 131
