module Lab4 where

import Data.List
import Test.QuickCheck

import SetOrd


-------------------------------- Exercise 1 ------------------------------------
-- Main contributor names:          Niels Zwemmer, Xavier van Dommelen
-- StudentIDs:                      (11025980, 11321458)
-- Approx. completion time:         Niels: 4 hours, Xavier: 1 hour

-- Generates a Set containing Ints, where it will select from the finishing
-- recursion step containing a set with one element and selecting the recursive
-- call where it will generate two new sets to combine. Combining is twice as likely as stopping.
genIntSet :: Gen (Set Int)
genIntSet = oneof [finishSet, appendSet, appendSet]
    where finishSet = do
            q <- arbitrary
            return $ Set [q]
          appendSet = do
            q <- arbitrary
            r <- arbitrary
            return $ unionSet q r

-- Extended the arbitrary class to also generate sets for a type a, for which the Ord
-- constrains applies. Stopping with a single element is twice as likely as combining two new
-- sets. Inspiration on how to write this in haskell was taken from
-- https://stackoverflow.com/questions/40089769/
instance (Arbitrary a, Ord a) => Arbitrary (Set a) where
    arbitrary = oneof [finishSet, finishSet, appendSet]
        where finishSet = do
                q <- arbitrary
                return $ Set [q]
              appendSet = do
                q <- arbitrary
                r <- arbitrary
                return $ unionSet q r

exercise1 :: IO ()
exercise1 = do
    putStrLn "The generators are made."


-------------------------------- Exercise 2 ------------------------------------
-- Main contributor names:          Niels Zwemmer, Xavier van Dommelen
-- StudentIDs:                      (11025980, 11321458)
-- Approx. completion time:         Niels: 5 hours, Xavier: 1 hour

setUnion :: (Ord a) => Set a -> Set a -> Set a
setUnion (Set []) setB = setB
setUnion (Set listA) (Set listB) = list2set (listA ++ listB)

setIntersect :: (Ord a) => Set a -> Set a -> Set a
setIntersect (Set []) _ = Set []
setIntersect (Set listA) (Set listB) = list2set (intersect listA listB)

setDifference :: (Ord a) => Set a -> Set a -> Set a
setDifference setA (Set []) = setA
setDifference (Set listA) (Set listB) = list2set (listA \\ listB)

-- Union can be tested by seeing whether for each of the sets,
-- they are contained within the union of said sets.
-- (Ergo.: they are subsets of their union).
testUnion :: (Ord a) => Set a -> Set a -> Bool
testUnion setA setB = subSet setA (setUnion setA setB) && subSet setB (setUnion setA setB)

-- For quickcheck
testUnion' :: Set Int -> Set Int -> Bool
testUnion' setA setB = subSet setA (setUnion setA setB) && subSet setB (setUnion setA setB)

-- testIntersect checks whether the result from performing an intersection
-- on two sets is equal to the manual calculation of the duplicate
-- elements in the combination of elements from both sets in a list.
testIntersect :: (Ord a) => Set a -> Set a -> Bool
testIntersect (Set listA) (Set listB) = intersection == dupFinder
    where
        intersection = setIntersect (Set listA) (Set listB)
        dupFinder = list2set (testIntersect' (listA ++ listB) [] [])

testIntersect' :: (Ord a) => [a] -> [a] -> [a] -> [a]
testIntersect' [] dups _ = dups
testIntersect' (x:xs) dups visited
    | x `elem` visited = testIntersect' xs (x:dups) visited
    | otherwise = testIntersect' xs dups (x:visited)

-- For quickcheck
testIntersect'' :: Set Int -> Set Int -> Bool
testIntersect'' (Set listA) (Set listB) = intersection == dupFinder
    where
        intersection = setIntersect (Set listA) (Set listB)
        dupFinder = list2set (testIntersect' (listA ++ listB) [] [])

-- The difference between two sets can be found by subtracting
-- set B from set A. Ergo.: result should be all elements in set A
-- that are not in set B.
testDifference :: (Ord a) => Set a -> Set a -> Bool
testDifference (Set listA) (Set listB) = difference == diffFinder
    where
        difference = setDifference (Set listA) (Set listB)
        diffFinder = list2set (testDifference' listA listB [])

-- For quickcheck
testDifference'' :: Set Int -> Set Int -> Bool
testDifference'' (Set listA) (Set listB) = difference == diffFinder
    where
        difference = setDifference (Set listA) (Set listB)
        diffFinder = list2set (testDifference' listA listB [])

testDifference' :: (Ord a) => [a] -> [a] -> [a] -> [a]
testDifference' [] _ result = result
testDifference' (x:xs) listB result
    | x `elem` listB = testDifference' xs listB result
    | otherwise = testDifference' xs listB (x:result)

exercise2 :: IO ()
exercise2 = do
    putStrLn "Examples:"
    putStrLn "setUnion (Set [1,2,3]) (Set [2,3,4])"
    print $ setUnion (Set [1,2,3]) (Set [2,3,4])

    putStrLn "For every pair of sets, it should hold that these sets"
    putStrLn "are both subsets of the union of said sets."
    putStrLn "Example input:"
    putStrLn "testUnion (Set [1,2,3]) (Set [2,3,4])"
    print $ testUnion (Set [1,2,3]) (Set [2,3,4])

    putStrLn "setIntersect (Set [1,2,3]) (Set [2,3,4])"
    print $ setIntersect (Set [1,2,3]) (Set [2,3,4])

    putStrLn "For every pair of sets, it should hold that only the"
    putStrLn "elements that are both in set a and set b should be in"
    putStrLn "the final result."
    putStrLn "Example input:"
    putStrLn "testIntersect (Set [1,2,3]) (Set [2,3,4])"
    print $ testIntersect (Set [1,2,3]) (Set [2,3,4])
    putStrLn "testIntersect' print:"
    putStrLn "testIntersect' [1,2,3,2,3,4] [] []"
    print $ testIntersect' [1,2,3,2,3,4] [] []

    putStrLn "setDifference (Set [1,2,3]) (Set [2,3,4])"
    print $ setDifference (Set [1,2,3]) (Set [2,3,4])

    putStrLn "For every pair of sets, it should hold that the "
    putStrLn "difference is setA - setB, meaning only all"
    putStrLn "elements in set A that are not in set B, "
    putStrLn "should remain."
    putStrLn "Example input:"
    putStrLn "testDifference (Set [1,2,3]) (Set [2,3,4])"
    print $ testDifference (Set [1,2,3]) (Set [2,3,4])
    putStrLn "testDifference' print:"
    putStrLn "testDifference' [1,2,3] [2,3,4] []"
    print $ testDifference' [1,2,3] [2,3,4] []

    putStrLn "For our remaining tests, we use our own generator"
    putStrLn "and the QuickCheck enabled one."
    putStrLn "Own generator:"
    putStrLn "Union property test:"
    quickCheck $ forAll genIntSet testUnion
    putStrLn "Intersect property test:"
    quickCheck $ forAll genIntSet testIntersect
    putStrLn "Difference property test:"
    quickCheck $ forAll genIntSet testDifference
    putStrLn ""
    putStrLn "QuickCheck generator:"
    putStrLn "Union property test:"
    quickCheck testUnion'
    putStrLn "Intersect property test:"
    quickCheck testIntersect''
    putStrLn "Difference property test:"
    quickCheck testDifference''
    putStrLn ""


-------------------------------- Exercise 3 ------------------------------------
-- Main contributor names:          Niels Zwemmer
-- StudentIDs:                      (11025980)
-- Approx. completion time:         1 hour

type Rel a = [(a, a)]

-- Given some relation, return its symmetric closure.
-- For any set R, the symmetric closure can be defined as the
-- union of R with its converse relation R^T or:
-- R u {(x,y) : (y, x) \in R}
-- Note: due to working with union and sets, it should be trivial
-- that duplicates in the output are not permitted, even though they
-- should not be in the input either. Nevertheless, a check is built in.
symClos :: Ord a => Rel a -> Rel a
symClos [] = []
symClos relation = symClos' relation []

symClos' [] result = reverse result
symClos' ((a, b):xs) result
    | (a,b) `elem` result = symClos' xs result
    | a == b = symClos' xs ((a,b):result) -- (a,a) is its own converse, so add it once
    | otherwise = symClos' xs ((b,a):(a,b):result)

exercise3 :: IO ()
exercise3 = do
    putStrLn "For any set R, the symmetric closure can be defined"
    putStrLn "as the union of R with its converse relation R^T or:"
    putStrLn "R u {(x,y) : (y, x) `elem` R}"
    putStrLn "Example:"
    putStrLn "symClos [(1,2),(2,3),(3,4)] --> "
    putStrLn "expected output: [(1,2),(2,1),(2,3),(3,2),(3,4),(4,3)]"
    putStr "actual output:   "
    print $ symClos [(1,2),(2,3),(3,4)]


-------------------------------- Exercise 4 ------------------------------------
-- Main contributor names:          Joey Lai
-- StudentIDs:                      (11057122)
-- Approx. completion time:         4 hours

-- Gets all the unique elements in a domain by looking at the relations.
-- Uses https://stackoverflow.com/questions/9786675/list-of-tuples-to-just-list-using-map-haskell
-- to convert list of tuples to list of elements and applies nub function
-- to get all the uniques.
relUniques :: Ord a => Rel a -> [a]
relUniques relations = nub (concat [[a, b] | (a, b) <- relations])

-- Gets all the unique x elements that have a relation to y in a Rel
relUniquesX :: Ord a => Rel a -> [a]
relUniquesX relations = nub (concat [[a] | (a, b) <- relations])

-- Check if all elements of the first list also occur in the second. The second list may
-- contain more elements.
checkSameElements :: (Eq a) => [a] -> [a] -> Bool
checkSameElements [] y = True
checkSameElements (x:xs) y = elem x y && checkSameElements xs y

-- Checks if a relation is serial: every element x of the domain must have some y with xRy.
isSerial :: (Eq a, Ord a) => [a] -> Rel a -> Bool
isSerial domain relations = checkSameElements domain (relUniquesX relations)

-- Property check that if the relation is serial with a given domain, then
-- the size of the relation should be at least the size of the domain.
prop_not_less_domain :: (Eq a, Ord a) => Rel a -> Property
prop_not_less_domain rel = isSerial (relUniques rel) rel ==> length rel >= length (relUniques rel)

-- Property check that if the length of the relation is smaller than the domain,
-- then the relation is not serial
prop_less_domain :: (Eq a, Ord a) => Rel a -> Property
prop_less_domain rel = (length (nub rel) < length domain) ==> not (isSerial domain (nub rel))
    where domain = relUniques rel

exercise4 :: IO ()
exercise4 = do
    -- 4.b
    putStrLn "Property check for 'if serial -> size of relation >= size of domain'\n"
    quickCheck $ forAll genRel prop_not_less_domain
    -- +++ OK, passed 100 tests.
    putStrLn "Property check for 'if size of domain > size of relation -> !serial'\n"
    quickCheck $ forAll genRel prop_less_domain
    -- +++ OK, passed 100 tests.
    putStrLn "\nDone"

    -- We can see that all properties hold in the random generated tests using
    -- quickcheck and our isSerial function.
    --  - if serial -> size of relation >= size of domain
    --  - if size of domain > size of relation -> !serial
    -- Therefore, we can conclude that the isSerial checker is correct on these
    -- properties.

    -- 4.c
    -- Consider the relation R = {(x, y) | x = y(mod n)}, where (mod n) is the
    -- modulo function in modular arithmetic and n > 0. Discuss whether (and when)
    -- R is serial.
    -- This relation is always serial, because it is reflexive for every n > 0:
    -- x - x = 0 and every n divides 0, so x = x(mod n). Each x is thus related
    -- to at least one element, namely itself.

    -- How can you test whether R is serial?
    -- For each element x in the domain, check that (x, x) is in the relation.
    -- With QuickCheck this can be done for random x and random n > 0.

    -- How can you prove that R is serial?
    -- By proving that R is reflexive, as is done above. The proof holds for an
    -- arbitrary x and n, so induction is not needed.


-------------------------------- Exercise 5 ------------------------------------
-- Main contributor names:          Niels Zwemmer
-- StudentIDs:                      (11025980)
-- Approx. completion time:         3 hours

infixr 5 @@

(@@) :: Eq a => Rel a -> Rel a -> Rel a
r @@ s = nub [ (x,z) | (x,y) <- r, (w,z) <- s, y == w ]

-- Given some relation, find the transitive closure of this relation.
-- Transitive closures can be informally described as "For every x \in [(x,y)],
-- there exists a path from x to any y \in relation by going through any other
-- pair within the relation." E.g.:
-- relation = [(1,2),(2,3),(3,4)]
-- transitive closure = [(1,2),(1,3),(1,4),(2,3),(2,4),(3,4)]
-- This can be explained as:
-- "There exists a path from 1 to 2, from 1 to 3 (namely 1 -> 2 -> 3),
--  from 1 to 4 (namely 1 -> 2 -> 3 -> 4), ..." and so on.
-- This function works by checking whether the input relation is equal to
-- the result of the relation appended to the attempt at finding a path between
-- sets within the relation. By using nub, the duplicates get filtered out and
-- eventually this will mean no new paths are found; hence the relation is now
-- equal to the closure. Both are sorted before comparing, because the order of the
-- pairs can keep changing even when no new pairs are found.
trClos :: Ord a => Rel a -> Rel a
trClos relation
    | sort relation == sort closure = sort relation
    | otherwise = trClos closure
    where closure = nub $ (relation @@ relation) ++ relation

exercise5 :: IO ()
exercise5 = do
    putStrLn "Please see the comments for a detailed explanation on transitive"
    putStrLn "closures."
    putStrLn "Example:"
    putStrLn "trClos [(1,2),(2,3),(3,4)] --> "
    putStrLn "expected output: [(1,2),(1,3),(1,4),(2,3),(2,4),(3,4)]"
    putStr "actual output:   "
    print $ trClos [(1,2),(2,3),(3,4)]


-------------------------------- Exercise 6 ------------------------------------
-- Main contributor names:          Julius Wagt, Joey Lai, Xavier van Dommelen
-- StudentIDs:                      (11109602, 11057122, 11321458)
-- Approx. completion time:         2 hours, 2 hours, 2 hours

-- Function that removes all duplicate relations from a relationlist
uniqueRel :: Eq a => Rel a -> Rel a
uniqueRel [] = []
uniqueRel (x:xs)
    | notElem x xs = x : uniqueRel xs
    | otherwise = uniqueRel xs

-- Generator for relations R for xRy, we force the x and y to be in range of 1,7
-- This was done to make sure that we get more related relations when generating
-- the pairs.
genRel :: Gen (Rel Int)
genRel = oneof [appendRel, appendRel, finishRel, finishRel]
    where finishRel = do
            return []
          appendRel = do
            s <- choose(1,7)
            t <- choose(1,7)
            v <- genRel
            return (uniqueRel ((s, t) : v))

-- Property that checks if sym xRy == sym (sym xRy)
propSymSame :: Rel Int -> Bool
propSymSame xs = symClos xs == symClos (symClos xs)

-- Property that checks if the newly generated set is equal or longer than the original set for
-- symmetry
propAtLeastSameLengthSym :: Rel Int -> Bool
propAtLeastSameLengthSym xs = length (symClos xs) >= length xs

-- Property that checks if the newly generated set is equal or longer than the original set for
-- transitive
propAtLeastSameLengthTrans :: Rel Int -> Bool
propAtLeastSameLengthTrans xs = length (trClos xs) >= length xs

-- Property that checks if trans xRy == trans (trans xRy)
propTransSame :: Rel Int -> Bool
propTransSame xs = trClos xs == trClos (trClos xs)

exercise6 :: IO ()
exercise6 = do
    putStrLn "For the tests we use a custom quickcheck Generators that generates relations xRy, \
        \where x and y are in range of 1 to 7,"
    putStrLn "to make it more common that the generated relations are connected"
    putStrLn "Tests for symmetry:"
    putStrLn "We check if sym (xRy) == sym (sym xRy), after calculating the symmetry once, there \
        \should be no more changes when repeating the symmetry closure,"
    putStrLn "because if you start with xRy and then add yRx, you will have all the variations of \
        \the relation, because generating xRy again (sym sym xRy) will just result in xRy again"
    quickCheck $ forAll genRel propSymSame
    putStrLn "Property that checks if the resulting length after applying the symmetry closure is \
        \equal or longer than the original"
    quickCheck $ forAll genRel propAtLeastSameLengthSym
    putStrLn "\nTest for transitive"
    putStrLn "We check if tran (xRy) == tran (tran xRy), after calculating the transitive closure \
        \once, there should be no more changes when repeating the transitive closure"
    quickCheck $ forAll genRel propTransSame
    putStrLn "Property that checks if the resulting length after applying the transitive closure \
        \is equal or longer than the original"
    quickCheck $ forAll genRel propAtLeastSameLengthTrans
    putStrLn "---"


-------------------------------- Exercise 7 ------------------------------------
-- Main contributor names:          Julius Wagt, Xavier van Dommelen
-- StudentIDs:                      (11109602, 11321458)
-- Approx. completion time:         1 hour, 1 hour

exercise7 :: IO ()
exercise7 = do
    putStrLn "We believe that there is a difference between the symmetric closure of the \
        \transitive closure of a relation R and the transitive closure of the symmetric closure \
        \of R:"
    putStrLn "The differences (additional relations) occur when first performing the symmetric \
        \closure afterwhich you perform the transitive closure"
    putStrLn "When first performing the symmetric relation first you create a relation for the \
        \transitive closure where the element can go"
    putStrLn "to itself, while this could not have been possible when first performing the \
        \transitive closure first in some cases\n"
    putStrLn "An example would be on the relation set [(1,2)]"
    putStrLn "If we first perform the symmetric closure we get [(1,2), (2,1)] and then the \
        \transitive closure we get [(1,2), (2,1), (1,1), (2,2)]"
    putStrLn "But in case of first calculating the transitive closure we get [(1,2)] and then the \
        \symmetric closure we get [(1,2), (2,1)]"
    putStrLn "This difference can occur because in the definition of transitive we say that if \
        \'a' points to 'b' and 'b' points to 'c' that then 'a' points to 'c',"
    putStrLn "but this can mean that 'a' == 'c' (so you get an 'a' points to 'a' in this case), \
        \which then results in more possibilities when you perform the symmetric closure first"


-------------------------------- Bonus -----------------------------------------
-- Main contributor names:          Julius Wagt
-- StudentIDs:                      (11109602)
-- Approx. completion time:         4 hours

-- Split a number into an array of digits and return it.
-- Taken from https://stackoverflow.com/questions/3989240/int-int-convert
digits :: Integer -> [Integer]
digits 0 = []
digits x = digits (x `div` 10) ++ [x `mod` 10]

-- Turn a list of digits back into a number. For every digit, the number so far is multiplied
-- by 10 and the digit is added: [1,2,3] -> 1 -> 12 -> 123.
-- Taken from: https://stackoverflow.com/a/1918515
toDigits :: [Integer] -> Integer
toDigits = foldl lst 0
    where lst num rest = 10 * num + rest

-- We create a full list that will contain all the cycles of our list. For example, if we have
-- the list: [1,2,3] then this will give us the list [1,2,3,1,2] since the sublists of this
-- will give us all the cycled lists, [1,2,3], [2,3,1] and [3,1,2]. We drop elements at the
-- front of the list and then take the amount of element according to the length of the initial
-- list.
perms :: Int -> [Integer] -> [Integer]
perms n num
    | n < length num = toDigits (take (length num) . drop n $ full_list) : perms (n+1) num
    | otherwise      = []
    where full_list = take (length num * 2 - 1) $ cycle num

-- We have created a list of cycled integers, now we need to check whether all of these are
-- prime. We do this by checking whether these numbers are in the initial prime list
arePrime :: [Integer] -> Bool
arePrime [] = True
arePrime (x:xs)
    | x `elem` allPrimes = arePrime xs
    | otherwise = False

-- We rotate through all prime numbers up to a million.
circular_primes :: [Integer] -> [Integer]
circular_primes [] = []
circular_primes (x:xs)
    | arePrime (perms 0 (digits x)) = x : circular_primes xs
    | otherwise                      = circular_primes xs

-- Generate primes up to a million.
allPrimes = takeWhile (<1000000) primes

-- This is the classic "divide by every prime up to the square root" version
-- of the primes list. Taken from http://www.cs.hmc.edu/~oneill/code/haskell-primes.zip
primes :: [Integer]
primes = 2 : [x | x <- [3..], all (\p -> x `mod` p > 0) (factorsToTry x)]
    where
       factorsToTry x = takeWhile (\p -> p*p <= x) primes

-- Initiate the function. We need to calculate how many circular primes there are below one million.
problem35 :: Int
problem35 = length $ circular_primes allPrimes

bonus :: IO ()
bonus = do
    putStrLn "-=-=-=-=-=-=-=-="
    putStrLn "Start bonus"
    putStrLn "-=-=-=-=-=-=-=-="
    -- Euler problem 35: Execution time = 190 SEC // Answer: 55
    putStrLn "== Euler Problem 35 | Expected answer: 55 =="
    print problem35

-- Mainfunction which runs the exercises immediately.
main :: IO ()
main = do
    exercise1
    exercise2
    exercise3
    exercise4
    exercise5
    exercise6
    exercise7
    bonus
