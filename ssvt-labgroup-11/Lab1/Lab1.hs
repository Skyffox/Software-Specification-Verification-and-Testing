module Lab1 where

import Data.List
import System.IO (hSetEncoding, stdout, utf8)
import Test.QuickCheck

prime :: Integer -> Bool
prime n = n > 1 && all (\ x -> rem n x /= 0) xs
    where xs = takeWhile (\ y -> y^2 <= n) primes

primes :: [Integer]
primes = 2 : filter prime [3..]

reversal :: Integer -> Integer
reversal = read . reverse . show

-- Generates only positive integers.
genPositiveIntegers :: Gen Integer
genPositiveIntegers = abs <$> (arbitrary :: Gen Integer) `suchThat` (> 0)

uniques :: Eq a => Gen a -> Gen [a]
uniques gen = nub <$> listOf gen

-- Everything above was given by the course; the exercises below are made by lab group 11.


-------------------------------- Exercise 1 ------------------------------------
-- Contributor name + studentID:    Joey Lai, 11057122
-- Approx. completion time:         2 hours.

-- Exercise 1(a)
e1_f1 :: Integer -> Integer
e1_f1 n = sum[k^2 | k <- [1..n]]

e1_f1' :: Integer -> Integer
e1_f1' n = (n*(n+1)*(2*n+1)) `div` 6

e1_testF :: Integer -> Bool
e1_testF n = let a = abs n in e1_f1 a == e1_f1' a

e1_testF2 :: [Integer] -> Bool
e1_testF2 = all (\x -> e1_f1 x == e1_f1' x)

-- Exercise 1(b)
e1_g1 :: Integer -> Integer
e1_g1 n = sum[k^3 | k <- [1..n]]

e1_g1' :: Integer -> Integer
e1_g1' n = ((n*(n+1)) `div` 2)^2

e1_testG1 :: Integer -> Bool
e1_testG1 n = let a = abs n in e1_g1 a == e1_g1' a

e1_testG2 :: [Integer] -> Bool
e1_testG2 = all (\x -> e1_g1 x == e1_g1' x)

exercise1 :: IO ()
exercise1 = do
    putStrLn "== 1²+2²+...+n² = (n(n+1)(2n+1)) / 6 =="
    putStrLn $ "Base case left hand side: for n=0: " ++ show (e1_f1 0)
    putStrLn $ "Base case right hand side: for n=0: " ++ show (e1_f1' 0)

    putStrLn "\n== Proof induction (Success) =="
    quickCheck e1_testF
    quickCheck $ forAll genPositiveIntegers e1_testF
    quickCheck $ forAll (uniques genPositiveIntegers) e1_testF2

    putStrLn "\n== 1³+2³+...+n³ = (n(n+1) / 2)² =="
    putStrLn $ "Base case left hand side: for n=0: " ++ show (e1_g1 0)
    putStrLn $ "Base case right hand side: for n=0: " ++ show (e1_g1' 0)
    putStrLn "== Proof induction (Success) =="
    quickCheck e1_testG1
    quickCheck $ forAll genPositiveIntegers e1_testG1
    quickCheck $ forAll (uniques genPositiveIntegers) e1_testG2
    putStrLn ""


-------------------------------- Exercise 2 ------------------------------------
-- Contributor name + studentID:    Xavier van Dommelen, 11321458.
-- Approx. completion time:         2 hours.

-- Given length n return amount of subsequences
calcSubSequences :: Integer -> Integer
calcSubSequences n = genericLength (subsequences [1..(fromInteger n)])

calcSubSequences' :: Integer -> Integer
calcSubSequences' n = 2^n

calcSubSequencesPlusOne' :: Integer -> Integer
calcSubSequencesPlusOne' n = 2^(n+1) -- for a list of length n + 1

calcSubSequencesPlusOne'' :: Integer -> Integer
calcSubSequencesPlusOne'' n = (2^n) * 2 -- for a list of length n + 1

compareSubsequences :: Integer -> Bool
compareSubsequences n = calcSubSequences n == calcSubSequences' n

compareSubsequencesPlusOne :: Integer -> Bool
compareSubsequencesPlusOne n = calcSubSequencesPlusOne'' n == calcSubSequencesPlusOne' n

-- Test directly if |P(A)| = 2^n. The size is capped, because the amount of work
-- doubles with every extra element and larger lists would never finish.
testSubsequences :: IO ()
testSubsequences = quickCheck $ forAll (choose (0, 15)) compareSubsequences

-- Test derived property  2^(k+1) = 2^k * 2
testSubsequencesPlusOne :: IO ()
testSubsequencesPlusOne = quickCheck $ forAll genPositiveIntegers compareSubsequencesPlusOne

exercise2 :: IO ()
exercise2 = do
    putStrLn "We want to prove by induction that if A is a finite list with |A| = n, then |P(A)| \
        \= 2^n"
    putStrLn "So if we want to test this for a basecase, we will use an empty list, n = 0, we \
        \will get for |P([])| = 2^0"
    putStrLn $ "Base case left hand side: " ++ show (calcSubSequences 0)
    putStrLn $ "Base case right hand side: " ++ show (calcSubSequences' 0)
    putStrLn "\nSo now we have proven it for a base case for a list B with length k"
    putStrLn "If we assume this to be true and we will look at a new list \
                \ of length k + 1 (added 1 new element) we know that we can replace for |P(A)| \
                \for 2^k * 2, since 2^k is the proofed base case and since we append a \
                \ new element we get twice the amount of the orginal subsequences.\n"
    putStrLn "As for our assumption we wil get 2^(k+1) when we add one new element."
    putStrLn "If we then compare 2^(k+1) with 2^k * 2 we see that this is the same"
    putStrLn "QuickTest result: "
    testSubsequencesPlusOne
    putStrLn "In this case we just tested the mathematical property of 2^(k+1) = 2^k * 2, which \
        \is a resulting property of what we defined earlier\n"
    putStrLn "If we wanted to test directly if |P(A)| = 2^n we would have a hard property to test, \
            \ since the amount of computation that would be nececarily if our hypothesis would be \
            \correct would be equal to 2^n"
    putStrLn "As is demonstrated in with the following test"
    testSubsequences
    putStrLn ""


-------------------------------- Exercise 3 ------------------------------------
-- Contributor name + studentID:    Xavier van Dommelen, 11321458.
-- Approx. completion time:         2 hours.

-- Generates all permutations given a list
perms :: [a] -> [[a]]
perms [] = [[]]
perms (x:xs) = concatMap (insrt x) (perms xs) where
    insrt x [] = [[x]]
    insrt x (y:ys) = (x:y:ys) : map (y:) (insrt x ys)

f1 :: [Integer] -> Int
f1 xs = length (perms xs) -- Amount of permutations bruteforced

f2 :: [Integer] -> Int
f2 xs = product [1..length xs] -- Amount of permutations according to n!

f3 :: [Integer] -> Bool
f3 xs = f1 xs == f2 xs -- actual test

-- The list length is capped at 8, because a list of n elements has n! permutations
-- and larger lists would never finish.
testPerms :: IO ()
testPerms = quickCheck $ forAll (resize 8 (uniques genPositiveIntegers)) f3

exercise3 :: IO ()
exercise3 = do
    putStrLn "We want to check if the amount of permutations of a list with n unique elements is \
        \equal to n!"
    putStrLn "length(perms([a,b,.., n])) == n!"
    putStrLn $ "Base case left hand side: for n=[1,2,3]: " ++ show (f1 [1,2,3])
    putStrLn $ "Base case right hand side: for n=[1,2,3]: " ++ show (f2 [1,2,3])
    putStrLn "So the base case holds so now we suppose a list of n distinct objects has n! \
        \permutations. Then there are n + 1 ways to insert a new object into one of these."
    putStrLn "Together this gives(n + 1) × n! = (n + 1)! permutations of a list of n + 1 distinct \
        \elements."
    putStrLn "\n If we test this with quickcheck call the function 'testPerms'"
    putStrLn "\n This checking is hard, since the amount of permutations grows with a \
        \multiplication of n for each time n increases with 1, which makes it hard to check for \
        \large n's."


-------------------------------- Exercise 4 ------------------------------------
-- Contributor name + studentID:    Niels Zwemmer, 11025980.
-- Approx. completion time:         45 minutes.

-- Function which checks for a list of integers ranging from 2 to 10000
-- whether the integer and its reverse are primes. If true,
-- it gets added to a list. Otherwise the recursion continues with the
-- remainder of the list.
findReversePrimes :: [Integer]
findReversePrimes = findReversePrimes' [2..10000]
findReversePrimes' [] = []
findReversePrimes' (n:ns)
    | prime n && prime (reversal n) = n : findReversePrimes' ns
    | otherwise = findReversePrimes' ns

-- https://stackoverflow.com/questions/47232335/
-- Checks whether some list is a sublist of another list.
subList :: Eq a => [a] -> [a] -> Bool
subList [] [] = True
subList _ []    = False
subList [] _    = True
subList (x:xs) (y:ys)
    | x == y    = subList xs ys
    | otherwise = subList (x:xs) ys

-- One test would be to check whether the resulting list of primes < 10000
-- indeed does consist only of primes.
test1ReversePrimes :: [Integer] -> Bool
test1ReversePrimes [] = False
test1ReversePrimes list1 = subList list1 (take 10000 primes)

-- The second test checks whether every element in the resulting list from
-- findReversePrimes has its reversed version in the list as well, with
-- the exception of primes that are equal to their reverse version
-- (e.g. 2, 3, 101).
test2ReversePrimes :: [Integer] -> Bool
test2ReversePrimes [] = True
test2ReversePrimes (n:ns)
    | n == reversal n = test2ReversePrimes (delete n ns)
    | elem (reversal n) ns = test2ReversePrimes (delete (reversal n) ns)
    | otherwise = False

-- The main entry point for the program.
exercise4 :: IO ()
exercise4 = do
    putStrLn "For this exercise, a list of primes < 10000 is constructed with "
    putStrLn "the property that each prime in the list has its reversal "
    putStrLn "in the list as well, on the condition that it is also a prime."
    putStrLn "The resulting list is as follows: \n"
    putStrLn "======findReversePrimes======"
    print findReversePrimes
    putStrLn "======findReversePrimes======\n"
    putStrLn "In order to test the validity of this list, "
    putStrLn "two tests were constructed.\n"
    putStrLn "- Are all integers in the list prime numbers?"
    print $ test1ReversePrimes findReversePrimes
    putStrLn "- Are all primes and their reversal (if not equal) in the list?"
    print $ test2ReversePrimes findReversePrimes
    putStrLn "\n"


-------------------------------- Exercise 5 ------------------------------------
-- Contributor name + studentID:    Niels Zwemmer, 11025980.
-- Approx. completion time:         45 minutes.

-- Function which find the lowest consecutive prime sum by going over the total
-- list of primes from left to right. As Haskell is a lazy programming language,
-- it allows for the full list of primes during function call and will just
-- stop after having taken 101 primes from said list.
findLowestConsecutivePrimeSum :: [Integer] -> Integer
findLowestConsecutivePrimeSum primesList
    | prime n = n
    | otherwise = findLowestConsecutivePrimeSum (drop 1 primesList)
    where n = sum (take 101 primesList)

-- This function is similar to the findLowestConsecutivePrimeSum function,
-- with the exception being that it also keeps track of all previously found
-- sums which do not satisfy the property of being a prime.
findLowestConsecutivePrimeSumMemorized :: [Integer] -> [Integer]
findLowestConsecutivePrimeSumMemorized primeList =
    findLowestConsecutivePrimeSumMemorized' primeList []
findLowestConsecutivePrimeSumMemorized' primeList listOfSums
    | prime n = n : listOfSums
    | otherwise = findLowestConsecutivePrimeSumMemorized' (drop 1 primeList) (n : listOfSums)
    where n = sum (take 101 primeList)

-- This function uses a map, which in turn uses the prime function for all
-- values in the primeSumList.
primeSumMapper :: [Integer] -> [Bool]
primeSumMapper = map prime

-- The main entry point for the program.
exercise5 :: IO ()
exercise5 = do
    putStrLn "For this exercise, the sum of 101 consecutive primes has to be "
    putStrLn "calculated, where the lowest sum has to be returned."
    putStrLn "In other terms: starting from the front of the list of primes, "
    putStrLn "take the first 101 primes and calculate the sum. If the result is "
    putStrLn "a prime, it means it is automatically the smallest possible prime."
    putStrLn "This is due to how the list of primes is already sorted "
    putStrLn "lowest-to-highest, and since the primes have to be consecutive, "
    putStrLn "we would effectively have some sort of filter running over the "
    putStrLn "list of primes. E.g.:"
    putStrLn "1st 101 primes: [|2, 3, 5, 7, 11, ..., 547|, 557, 563, ...]"
    putStr "sum = "
    print $ sum (take 101 primes)
    putStr "      ^^^^^ not a prime: prime $ sum (take 101 primes) = "
    print $ prime $ sum (take 101 primes)
    putStrLn "Drop the first prime, start from the second and take 101 primes"
    putStrLn "once again."
    putStrLn "2nd 101 primes: [2, |3, 5, 7, 11, ..., 547, 557|, 563, ...]"
    putStrLn "3rd 101 primes: [2, 3, |5, 7, 11, ..., 547, 557, 563|, ...]"
    putStrLn "... "
    putStrLn "until the sum of the list becomes a prime as well."
    putStrLn "Using our code, we find the smallest sum to be:"
    putStrLn "---------------"
    print $ findLowestConsecutivePrimeSum primes
    putStrLn "---------------"
    putStrLn "Even though it is guaranteed that the prime that is found is the"
    putStrLn "smallest prime possible due to the property of the list of primes"
    putStrLn "being an ordered list of lower->higher, there is one way to test"
    putStrLn "whether the found prime sum is truely the first prime."
    putStrLn "We have created a testfunction which keeps track of all found"
    putStrLn "prime sums, of which the output can then be verified by a simple"
    putStrLn "map function."
    putStrLn "Once again, using our code:"
    putStrLn "----List of prime sums found----"
    print $ findLowestConsecutivePrimeSumMemorized primes
    putStrLn "--List of booleans describing actual primes in the prime sum list--"
    print $ primeSumMapper $ findLowestConsecutivePrimeSumMemorized primes
    putStr "Thus we find that: "
    print $ findLowestConsecutivePrimeSum primes
    putStrLn "is indeed the lowest prime sum that is also a prime itself."
    putStrLn "n.b. notice how the first sum of the 101 primes is also in the list"
    putStrLn "further verifying the correctness of our application."


-------------------------------- Exercise 6 ------------------------------------
-- Contributor name + studentID:    Niels Zwemmer, 11025980
-- Approx. completion time:         1 hour.

-- Function whichs goes through consecutive primes, ever increasing the list considered until a
-- product is found which, when added to 1, refutes the conjecture that: if (P1, ..., Pn), then
-- (P1 X ... X Pn) + 1 = prime. Keeping track of all considered prime sublists, and finally
-- prepending the product to the resulting list.
findLowestConjectureCounterexample :: [Integer] -> [[Integer]]
findLowestConjectureCounterexample primesList = findLowestConjectureCounterexample' primesList [] 0
findLowestConjectureCounterexample' primesList trackingList counter
    | not (prime (product n + 1)) = lowestProduct : lowestPrimes
    | otherwise = findLowestConjectureCounterexample' primesList (n : trackingList) (counter+1)
    where n = take (counter+1) primesList
          lowestProduct = [product (head lowestPrimes)]
          lowestPrimes = n : trackingList

-- The main entry point for the program.
exercise6 :: IO ()
exercise6 = do
    putStrLn "For this exercise, the product of a list of consecutive primes has to be "
    putStrLn "calculated, where the lowest product that refutes the assignment conjecture"
    putStrLn "has to be returned."
    putStrLn "The assignment conjecture is as follows:"
    putStrLn "If P1, ..., Pn is a list of consecutive primes starting from 2, then (P1 X ... X \
        \Pn) + 1 is also prime."
    putStrLn "The lowest product counterexample can be found by running:"
    putStrLn "findLowestConjectureCounterexample primes"
    putStrLn "With the result being:"
    print $ findLowestConjectureCounterexample primes
    putStrLn "The resulting list contains all the steps from using only 2 as a prime number (to \
        \the right),"
    putStrLn "all the way to the first encounter of a product of primes that would refute the \
        \conjecture of product + 1 = prime."
    putStrLn "At the very front of the list, the product result of the lastly considered list of \
        \primes"
    putStrLn "can be found."


-------------------------------- Exercise 7 ------------------------------------
-- Contributor name + studentID:    Joey Lai, 11057122, Julius Wagt, 11109602
-- Approx. completion time:         6 hours.

-- Split a number into an array of digits and return it.
-- Taken from https://stackoverflow.com/questions/3989240/int-int-convert
digits :: Integer -> [Integer]
digits 0 = []
digits x = digits (x `div` 10) ++ [x `mod` 10]

-- Doubles a digit from the credit card and returns the results. If the result
-- is higher than 9, 9 will be subtracted from the result before it is returned.
luhnDouble :: Integer -> Integer
luhnDouble n
    | n*2 > 9 = n*2 - 9
    | otherwise = n*2

-- Sums the digits after applying luhnDouble to every second one. The caller passes the
-- digits in reverse order and starts counting at 1, so the digits with an even index are doubled.
totalLuhn :: Integer -> [Integer] -> Integer
totalLuhn _ [] = 0
totalLuhn index [x]
    | even index = luhnDouble x
    | otherwise = x
totalLuhn index (x:xs)
    | even index = luhnDouble x + totalLuhn (index + 1) xs
    | otherwise = x + totalLuhn (index + 1) xs

-- Applies the totalLuhn function on a number input and check whether the
-- result is divisible by 10. If it is, return true. otherwise false.
luhn :: Integer -> Bool
luhn n
    | totalLuhn 1 (reverse (digits n)) `mod` 10 == 0 = True
    | otherwise = False

-- Return the length of a number.
cardLength :: Integer -> Integer
cardLength 0 = 0
cardLength x = cardLength (x `div` 10) + 1

-- Return the first n numbers of a numbers.
takeN :: Int -> Integer -> Integer
takeN n xs = foldl (\x y -> 10*x+y) 0 (take n (digits xs))

-- American Express: starts with 34 or 37 and passes the Luhn check.
checkAmericanExpress :: Integer -> Bool
checkAmericanExpress card
    | takeN 2 card == 34 = luhn card
    | takeN 2 card == 37 = luhn card
    | otherwise = False

-- Visa: starts with 4 and passes the Luhn check.
checkVisa :: Integer -> Bool
checkVisa card
    | takeN 1 card == 4 = luhn card
    | otherwise = False

-- MasterCard: starts with 2221-2720 or 51-55 and passes the Luhn check.
checkMaster :: Integer -> Bool
checkMaster card
    | (takeN 4 card > 2220) && (takeN 4 card < 2721) = luhn card
    | (takeN 2 card > 50) && (takeN 2 card < 56) = luhn card
    | otherwise = False

-- The functions below also check the card length: 15 digits for American Express, 16 for the
-- others.
isAmericanExpress, isVisa, isMasterCard :: Integer -> Bool
isAmericanExpress card
    | cardLength card == 15 = checkAmericanExpress card
    | otherwise = False

isVisa card
    | cardLength card == 16 = checkVisa card
    | otherwise = False

isMasterCard card
    | cardLength card == 16 = checkMaster card
    | otherwise = False

-- Basic checks to see what cards are valid.
exercise7 :: IO ()
exercise7 = do
    putStrLn "\n== Basic luhn implementation =="

    putStrLn "== Valid credit cards =="
    putStrLn $ "Luhn(79927398713): " ++ show (luhn 79927398713)

    putStrLn "\n== Non valid credit cards =="
    putStrLn $ "Luhn(79927398711): " ++ show (luhn 79927398711)

    putStrLn "\n== Valid American Express card =="
    putStrLn $ "isAmericanExpress(340000000000009): " ++ show (isAmericanExpress 340000000000009)
    putStrLn $ "isAmericanExpress(370000000000002): " ++ show (isAmericanExpress 370000000000002)

    putStrLn "== Non valid American Express cards =="
    putStrLn $ "isAmericanExpress(340000000000000): " ++ show (isAmericanExpress 340000000000000)

    putStrLn "\n== Valid Visa card =="
    putStrLn $ "isVisa(4111111111111111): " ++ show (isVisa 4111111111111111)

    putStrLn "== Non valid Visa cards =="
    putStrLn $ "isVisa(4111111111111112): " ++ show (isVisa 4111111111111112)

    putStrLn "\n== Valid MasterCard card =="
    putStrLn $ "isMasterCard(5500000000000004): " ++ show (isMasterCard 5500000000000004)

    putStrLn "== Non valid MasterCard cards =="
    putStrLn $ "isMasterCard(5500000000000005): " ++ show (isMasterCard 5500000000000005)


-------------------------------- Exercise 8 ------------------------------------
-- Contributor name + studentID:    Xavier van Dommelen 11321458, Julius Wagt 11109602
-- Approx. completion time:         2 hours, 1 hour 30 minutes

data Boy = Matthew | Peter | Jack | Arnold | Carl
            deriving (Eq,Show, Enum)

accuses :: Boy -> Boy -> Bool

-- Matthew says Carl didn't do it, and neither did I.
accuses Matthew boy2
    | boy2 == Carl = False
    | boy2 == Matthew = False
    | otherwise = True

-- Peter says it was Matthew or it was Jack.
accuses Peter boy2
    | boy2 == Matthew = True
    | boy2 == Jack = True
    | otherwise = False

-- Jack says Matthew and Peter are both lying so if we now change the previous two statements
-- in case of Jack:
--      * for Matthew this means: Carl did it or Matthew did it
--      * for Peter this means: Matthew and Jack are innocent
-- ==> This leads to that he only accuses Carl, because Matthew is innocent according
--     to the second statement
accuses Jack boy2
    | boy2 == Carl = True
    | otherwise = False

-- Arnold says that Matthew or Peter is speaking the truth, but not both.
-- So we get two possible cases according to Arnold
-- Matthew is telling the truth and Peter is lying
--      * Matthew) Carl didn't do it, and neither did I (Matthew).
--      * Peter) Matthew and Jack are innocent => Carl,Matthew & Jack are innocent
-- Matthew is lying and Peter is telling the truth
--      * Matthew) Carl did it or I (Matthew) did it
--      * Peter)  It was Matthew or it was Jack.
-- => In the first case it is Peter or Arnold, in the second case it is Matthew.
--      It can not be Jack (both speak the truth) or Carl (both lie).
accuses Arnold boy2 = accuses Matthew boy2 /= accuses Peter boy2

-- Carl says What Arnold says is not true.
-- This would mean that the statement of Arnold could be written as
--      * Matthew and Peter are speaking the truth
--          Matthew) Carl didn't do it, and neither did I (Matthew).
--          Peter) It was Matthew or it was Jack.
--              => It is Jack
--      * Matthew and Peter are both lying
--          Matthew) Carl did it or I (Matthew)
--          Peter) Matthew and Jack are innocent
--              => Carl Did it
accuses Carl boy2
    | boy2 == Jack = True
    | boy2 == Carl = True
    | otherwise = False

-- All boys whose statement is true if the given boy is the thief.
accusers :: Boy -> [Boy]
accusers boy = [x | x <- [Matthew ..], accuses x boy]

-- Three of the boys always tell the truth and two always lie. So for the real thief
-- exactly three statements are true, which means that he has exactly three accusers.
guilty :: [Boy]
guilty = [boy | boy <- [Matthew ..], length (accusers boy) == 3]

-- The boys who tell the truth are the ones who accuse the thief.
honest :: [Boy]
honest = nub (concatMap accusers guilty)

exercise8 :: IO ()
exercise8 = do
    putStrLn "Three of the boys always tell the truth and two always lie. For every boy we list"
    putStrLn "whose statements are true if he is the thief:"
    mapM_ (\boy -> putStrLn $ show boy ++ ": " ++ show (accusers boy)) [Matthew ..]
    putStrLn "The thief is the only boy for whom exactly three statements are true."
    putStrLn $ "Guilty: " ++ show guilty
    putStrLn $ "Honest: " ++ show honest


-------------------------------- Bonus -----------------------------------------
-- Contributor name + studentID:    Julius Wagt 11109602
-- Approx. completion time:         2 hours

-- Find a pythagorean triplet, this is a set of three natural numbers where a < b < c and for
-- which a^2 + b^2 = c^2. We find a pythagorean triplet for which a + b + c = 1000 and return
-- the product of a b c.
problem9 :: Integer
problem9 = product(head([[a, b, c] | c <- [1..1000], b <- [1..1000 - c], a <- [1..1000 - c - b],
                                     a + b + c == 1000, a^2 + b^2 == c^2]))

-- Generate prime numbers and filter all even numbers since those would never be prime. I would
-- have rather done this with a sieve.
findPrimes :: [Integer]
findPrimes = lst (2 : [3, 5..2000000])
    where lst (h:t) = h : lst [x | x <- t, x `mod` h /= 0]

-- Return the sum of all primes below 2 million.
problem10 :: Integer
problem10 = sum findPrimes

-- Keeps the first number and removes all its multiples from the rest, repeatedly.
-- Given [2..n] this returns all primes up to n.
sieve :: [Integer] -> [Integer]
sieve [] = []
sieve (n:ns) = n : sieve (filter (\m -> rem m n /= 0) ns)

-- We find an arithmetic sequence with four digits in which the terms increase by 3330. The
-- found numbers in this sequence must be prime and be permutations of each other. We filter
-- number 1487 since this was the sequence given in the example. We return a 12 digit number
-- which is formed by concatenating the found sequence.
problem49 :: [[Char]]
problem49 =
    [show x ++ show y ++ show z |
        x <- fourDigitPrimes, y <- fourDigitPrimes, z <- fourDigitPrimes,
        z > y, y > x, z - y == 3330, y - x == 3330,
        sort (digits x) == sort (digits y), sort (digits x) == sort (digits z)]
    where fourDigitPrimes = [x | x <- sieve [2..9999], x > 999, x /= 1487]

-- Main function which runs the exercises immediately. The bonus is left out
-- because it can take hours; run it by hand from ghci.
main :: IO ()
main = do
    -- The output contains non-ASCII characters, which crash on a default Windows console.
    hSetEncoding stdout utf8
    exercise1
    exercise2
    exercise3
    exercise4
    exercise5
    exercise6
    exercise7
    exercise8

-- Run at own risk, long runtime.
bonus :: IO ()
bonus = do
    -- Euler problem 9: Execution time = 73 SEC // Answer: 31875000
    putStrLn "== Euler Problem 9 =="
    print problem9

    -- Euler problem 10: Execution time = 9936 SEC // Answer: 142913828922 It is verrrry slow,
    -- since it is not the sieve of Eratosthenes and uses trial division. But it does produce
    -- the right answer eventually.
    putStrLn "== Euler Problem 10 =="
    print problem10

    -- -- Euler problem 49: Execution time = 390 SEC // Answer: 296962999629
    putStrLn "== Euler Problem 49 =="
    print problem49
