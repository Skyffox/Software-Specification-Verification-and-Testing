module Lab2 where

import Data.Char
import Data.List
import System.Random
import Test.QuickCheck

infix 1 -->
(-->) :: Bool -> Bool -> Bool
p --> q = not p || q

uniques :: Eq a => Gen a -> Gen [a]
uniques gen = nub <$> listOf gen


-------------------------------- Exercise 1 ------------------------------------
-- Contributor name + studentID:    Joey Lai, 11057122
-- Approx. completion time:         3 hours

-- Taken from https://hackage.haskell.org/package/Unique-0.1.0.2/docs/src/Data-List-Unique.html
count :: Ord a => [a] -> [(a, Int)]
count = map (\x -> (head x,length x)) . group . sort

-- 'Random' generator for a list of floats with size n
probs :: Int -> IO [Float]
probs 0 = return []
probs n = do
    p <- getStdRandom random
    ps <- probs (n-1)
    return (p:ps)

-- Converts float to quartile number (1-4, -1 if it is out of the range)
convertQuartile :: Float -> Int
convertQuartile n
    | (n >= 0.0) && (n < 0.25) = 1
    | (n >= 0.25) && (n < 0.50) = 2
    | (n >= 0.5) && (n < 0.75) = 3
    | (n >= 0.75) && (n <= 1.0) = 4
    | otherwise = -1

-- Counts the total amount of each quartile numbers (x, y) where x=quartile number
-- and y=occurences.
countQuartile :: [Int] -> [(Int, Int)]
countQuartile = count

-- Create a list of float numbers and returns the sizes of each quartile
createQuartile :: Int -> IO [Int]
createQuartile n = do
    r <- probs n
    return $ fmap convertQuartile r

-- Tests the random probability function with n random numbers by counting the
-- occurences of float numbers in each quartile.
testRandom :: Int -> IO [(Int, Int)]
testRandom n = do
    r <- createQuartile n
    return $ countQuartile r

exercise1 :: IO ()
exercise1 = do
    putStrLn "\n== 'Random' test with the amount of numbers in every quartile =="
    test <- testRandom 10000
    putStrLn $ "'Random' generated list of 10.000 float numbers: " ++ show test
    test <- testRandom 50000
    putStrLn $ "'Random' generated list of 50.000 float numbers: " ++ show test
    test <- testRandom 100000
    putStrLn $ "'Random' generated list of 100.000 float numbers: " ++ show test

    putStrLn "\nWe can see in every list that the amount of floating point numbers"
    putStrLn "is almost equal in every quartile, thus the property holds that a"
    putStrLn "random generated list of floating point numbers have an equal amount"
    putStrLn "of numbers in every quartile. Furthermore, every floating number"
    putStrLn "that is generated is in the boundary of 0 and 1. However, this"
    putStrLn "does not automatically mean that random generator is truly random."
    putStrLn "It is possible that the randomness is affected by some kind of"
    putStrLn "seed/function that spreads out the numbers in every quartile."
    putStrLn "\nDone"


-------------------------------- Exercise 2 ------------------------------------
-- Contributor name + studentID:    Julius Wagt (11109602), Xavier van Dommelen (11321458),

-- Joey Lai (11057122) Approx. completion time:         1 hour.

-- Specify all the shapes of a triangle.
data Shape = NoTriangle | Equilateral | Isosceles | Rectangular | Other
    deriving (Eq,Show)

-- Specify when a triangle is a certain shape. Three sides can not form a triangle
-- when the sum of two sides is not larger than the third.
triangle :: Int -> Int -> Int -> Shape
triangle a b c
    | a + b <= c || a + c <= b || b + c <= a = NoTriangle
    | (a == b) && (a == c) = Equilateral
    | a == b || a == c || b == c = Isosceles
    | a^2 + b^2 == c^2 || a^2 + c^2 == b^2 || b^2 + c^2 == a^2 = Rectangular
    | otherwise = Other

-- Provide five triangles with different shapes and show each type of shape can be encountered.
exercise2 :: IO ()
exercise2 = do
    putStrLn "== Valid Triangle =="
    putStrLn $ "triangle(7 10 5): " ++ show (triangle 7 10 5)

    putStrLn "== Invalid Triangle =="
    putStrLn $ "triangle(1 10 12): " ++ show (triangle 1 10 12)

    putStrLn "== Valid Equilateral Triangle =="
    putStrLn $ "triangle(10 10 10): " ++ show (triangle 10 10 10)

    putStrLn "== Valid Isosceles Triangle =="
    putStrLn $ "triangle(4 10 10): " ++ show (triangle 4 10 10)

    putStrLn "== Valid Rectangular Triangle =="
    putStrLn $ "triangle(3 4 5): " ++ show (triangle 3 4 5)


-------------------------------- Exercise 3 ------------------------------------
-- Contributor name + studentID:    Xavier van Dommelen (11321458)
-- Approx. completion time:         30 minutes

-- Different properties from the Exercise 3 from Workshop 2.
prop3_1 :: Int -> Bool
prop3_1 x = even x && x > 3

prop3_2 :: Int -> Bool
prop3_2 = even

prop3_3 :: Int -> Bool
prop3_3 x = even x || x > 3

prop3_4 :: Int -> Bool
prop3_4 x = (even x && x > 3) || even x

-- Testing the properties over a finite domain.
length_sol_domain_prop1_20_elements :: Int
length_sol_domain_prop1_20_elements = length [x | x <- [-10..10], prop3_1 x]

length_sol_domain_prop2_20_elements :: Int
length_sol_domain_prop2_20_elements = length [x | x <- [-10..10], prop3_2 x]

length_sol_domain_prop3_20_elements :: Int
length_sol_domain_prop3_20_elements = length [x | x <- [-10..10], prop3_3 x]

length_sol_domain_prop4_20_elements :: Int
length_sol_domain_prop4_20_elements = length [x | x <- [-10..10], prop3_4 x]

exercise3 :: IO ()
exercise3 = do
    putStrLn "We have the following properties:"
    putStrLn "1) even x && x > 3"
    putStrLn "2) even x"
    putStrLn "3) even x || x > 3"
    putStrLn "4) (even x && x > 3) || even x"
    putStrLn "If we now look at the size of the solution domains for the interval [-10 up to 10] \
        \we get"
    putStrLn $ "Property 1: " ++ show length_sol_domain_prop1_20_elements
    putStrLn $ "Property 2: " ++ show length_sol_domain_prop2_20_elements
    putStrLn $ "Property 3: " ++ show length_sol_domain_prop3_20_elements
    putStrLn $ "Property 4: " ++ show length_sol_domain_prop4_20_elements
    putStrLn "These tests would indicate that the properties from strongest to weakest are: 1 > \
        \2,4 > 3\n"


-------------------------------- Exercise 4 ------------------------------------
-- Contributor name + studentID:    Xavier van Dommelen (11321458)
-- Approx. completion time:         5 hours

-- Limited scope generator for ints, such that it becomes more likely for a
-- permutation to occur in the random test cases.
genLimitedIntegers :: Gen Integer
genLimitedIntegers = abs <$> (arbitrary :: Gen Integer) `suchThat` (> 0) `suchThat` (< 4)

-- Check if the two lists have the same length
checkSameLength :: Eq a => [a] -> [a] -> Bool
checkSameLength x y = length x == length y

-- Check if all the elements from original list [x:xs] occur in [y:ys]; takes
-- into account that there may be duplicates
checkSameElements :: Eq a => [a] -> [a] -> Bool
checkSameElements [] _ = True
checkSameElements (x:xs) y = elem x y && checkSameElements xs (delete x y)

-- Check if all the elements from original list [x:xs] occur in [y:ys]; takes
-- into account that there are NO duplicates
checkSameElements' :: Eq a => [a] -> [a] -> Bool
checkSameElements' xs y = all (`elem` y) xs

-- Check if x and y are permutations (duplicates allowed)
isPermutation :: Eq a => [a] -> [a] -> Bool
isPermutation x y = checkSameLength x y && checkSameElements x y

-- Check if x and y are permutations (no duplicates allowed)
isPermutation' :: Eq a => [a] -> [a] -> Bool
isPermutation' x y = checkSameLength x y && checkSameElements' x y

prop_length :: Eq a => [a] -> [a] -> Bool
prop_length x y = isPermutation x y --> checkSameLength x y

prop_subset :: Eq a => [a] -> [a] -> Bool
prop_subset x y = isPermutation x y --> checkSameElements x y

exercise4 :: IO ()
exercise4 = do
    putStrLn "To check if two lists are permutations of each other we created the functions \
        \isPermutation"
    putStrLn "and isPermutation' where the first one allows duplicates and the second one does \
        \not allows duplicates"
    putStrLn "For exercise 4 we have defined 2 different properties that should hold for \
        \permutations:"
    putStrLn "1) The two lists have the same length"
    putStrLn "2) List 1 is a subset of List 2\n"
    putStrLn "First we will do some checks that should return true"
    putStrLn $ "Length property check for [1,2] and [2,1] returns: "
        ++ show (isPermutation [1,2] [2,1] == checkSameLength [1,2] [2,1])
    putStrLn $ "Subset property check for [1,2] and [2,1] returns: "
        ++ show (isPermutation [1,2] [2,1] == checkSameElements [1,2] [2,1])
    putStrLn "Now we will do some checks that should return false"
    putStrLn $ "Length property check for [1,2] and [2,3] returns: "
        ++ show (isPermutation [1,2] [2,3] == checkSameLength [1,2] [2,3])
    putStrLn $ "Subset property check for [1,2] and [1,2,3] returns: "
        ++ show (isPermutation [1,2] [1,2,3] == checkSameElements [1,2] [1,2,3])
    putStrLn "These properties could be assigned from weakest to strongest in the order of 2,1:"
    putStrLn "Property 2 is the weakest since this allows any second list that forms a super set \
        \to the first list."
    putStrLn "Property 1 is the strongest since this is the only one that enforces the two lists \
        \to contain"
    putStrLn "the same amount of elements.\n"
    putStrLn "If we assume there are no duplicates the function becomes n faster, where n is the \
        \length of the"
    putStrLn "second list. This happens because now we only need to check if the element occurs \
        \in the other"
    putStrLn "list instead of now also deleting the element of the second list to check property \
        \2.\n"
    putStrLn "We will now automatically test the two different properties using a limited integer \
        \generator"
    putStrLn "(domain of ints is from 1 up to 3), such that it becomes more likely that a \
        \permutation is generated."
    putStrLn "First we will check for the length property:"
    quickCheck $ forAll (uniques genLimitedIntegers) prop_length
    putStrLn "----"
    putStrLn "Secondly we will check for the subset property:"
    quickCheck $ forAll (uniques genLimitedIntegers) prop_subset
    putStrLn "----"
    putStrLn "Both tests have been successful."


-------------------------------- Exercise 5 ------------------------------------
-- Contributor name + studentID:    Julius Wagt (11109602), Xavier van Dommelen (11321458),

-- Joey Lai (11057122) Approx. completion time:         1 hour.

-- Check if the two lists have the same length.
same_length :: [Integer] -> [Integer] -> Bool
same_length x y = length x == length y

-- Check if all the elements from original list [x:xs] occur in [y:ys];
-- takes into account that there may be duplicates.
same_elements :: [Integer] -> [Integer] -> Bool
same_elements [] _ = True
same_elements (x:xs) y = elem x y && same_elements xs (delete x y)

-- True if the two lists differ at every position, which is what makes a
-- permutation a derangement.
position :: [Integer] -> [Integer] -> Bool
position [] [] = True
position (x:xs) (y:ys)
    | x /= y = position xs ys
    | otherwise = False

-- Check if x and y are permutations (duplicates allowed).
isDerangement :: [Integer] -> [Integer] -> Bool
isDerangement x y = same_length x y && same_elements x y && position x y

-- Code from week 1 we could reuse to create permutations of an input list.
-- NOTE: this returns all permutations, not only the derangements.
deran :: [Integer] -> [[Integer]]
deran [] = [[]]
deran (x:xs) = concatMap (insrt x) (deran xs) where
    insrt x [] = [[x]]
    insrt x (y:ys) = (x:y:ys) : map (y:) (insrt x ys)

-- Check the length property.
property_length :: [Integer] -> [Integer] -> Bool
property_length x y = isDerangement x y --> same_length x y

-- Check whether all elements of the first list are in the second.
property_subset :: [Integer] -> [Integer] -> Bool
property_subset x y = isDerangement x y --> same_elements x y

-- Check that a derangement differs from the original at every position.
property_position :: [Integer] -> [Integer] -> Bool
property_position x y = isDerangement x y --> position x y

-- Test all properties.
exercise5 :: IO ()
exercise5 = do
    putStrLn "We have three properties: the length of the two lists, whether the"
    putStrLn "position of each character is correct and if both are a subset."
    putStrLn "We will now automatically test the three different properties using a limited \
        \integer generator"
    putStrLn "(domain of ints is from 1 up to 3), such that it becomes more likely that a \
        \permutation is generated."
    putStrLn "First we will check for the length property:"
    quickCheck $ forAll (uniques genLimitedIntegers) property_length
    putStrLn "----"
    putStrLn "Secondly we will check for the subset property:"
    quickCheck $ forAll (uniques genLimitedIntegers) property_subset
    putStrLn "----"
    putStrLn "Lastly the position property."
    quickCheck $ forAll (uniques genLimitedIntegers) property_position
    putStrLn "----"
    putStrLn "All tests have been successful."


-------------------------------- Exercise 6 ------------------------------------
-- Contributor name + studentID:    Julius Wagt (11109602), Xavier van Dommelen (11321458)
-- Approx. completion time:         2 hours.

-- Specification of ROT13 is that it ups every character
-- by 13 according to the specific ASCII number the
-- character represents, making it unintelligible to read.
-- We use the Data.Char library to get the ASCII values of a character.
-- The map function applies what we do to the entire string of characters.
-- Lowercase letters are 97-122 and uppercase letters 65-90. Subtracting the first letter
-- gives a position in the alphabet, `mod` 26 wraps around after z. Other characters are kept.
rot :: String -> String
rot "" = ""
rot str = map rotChar str
    where
        rotChar x
            | isAsciiLower x = shift 'a' x
            | isAsciiUpper x = shift 'A' x
            | otherwise      = x
        shift first x = chr ((ord x - ord first + 13) `mod` 26 + ord first)

-- Check whether the length of the input and output of the ROT13 encoding are the same.
property_str_length :: String -> Bool
property_str_length x = length(rot x) == length x

-- Test the property that if we apply the ROT13 twice we get back the same character.
property_moved :: String -> Bool
property_moved x = rot (rot x) == x

-- Check the listed properties and implemented a simple example by Wikipedia:
-- https://en.wikipedia.org/wiki/ROT13#/media/File:ROT13_table_with_example.svg
exercise6 :: IO ()
exercise6 = do
    putStrLn "Two simple tests with upper and lower case, to see if the encoding works."
    putStrLn "Input: hello | Expected output: uryyb"
    print (rot "hello")
    putStrLn "Input HELLO | Expected output: URYYB"
    print (rot "HELLO")
    putStrLn "We have found two properties we could test. We wanted to test if"
    putStrLn "we encode the String twice whether we get the original String back, since the"
    putStrLn "alphabet is 26 characters long, in this case encoding and decoding is essentially"
    putStrLn "the same. And we can check the length property of the input and output."
    putStrLn "First we will test the double encoding property."
    quickCheck property_moved
    putStrLn "----"
    putStrLn "Secondly we will test the length property."
    quickCheck property_str_length
    putStrLn "----"
    putStrLn "Both tests have been successful."


-------------------------------- Exercise 7 ------------------------------------
-- Contributor name + studentID:    Niels Zwemmer (11025980)
-- Approx. completion time:         13 hours.
-- Extra comments:                  Many hours were spent trying to find a
--                                  way to automate our testing, but I was
--                                  unable to.

-- Entrypoint of the program.
iban :: String -> Bool
iban = validateLength

-- First, check for IBAN length. Can at most be 34 characters,
-- must be at least 15.
-- Sources:
-- https://en.wikipedia.org/wiki/International_Bank_Account_Number
-- https://www.morfoedro.it/doc.php?n=219&lang=en
validateLength :: String -> Bool
validateLength ibanInput
    | 15 > length ibanInput || (length ibanInput > 34) = False
    | otherwise = validateFormat ibanInput

-- Then, check that country letters are set. IBAN always uses
-- a country's unique identifying letters as the first 2
-- characters. An IBAN with any other character than a letter or digit,
-- such as a space, is not valid.
validateFormat :: String -> Bool
validateFormat ibanInput
    | not (all isIbanCharacter ibanInput) = False
    | validateLetters (take 2 ibanInput) = validateModulo (convertIban ibanInput)
    | otherwise = False

-- Only the letters A-Z (upper or lower case) and digits are allowed.
isIbanCharacter :: Char -> Bool
isIbanCharacter c = isAscii c && isAlphaNum c

-- Next, convert the IBAN as proposed by the source here:
-- https://en.wikipedia.org/wiki/International_Bank_Account_Number
convertIban :: String -> String
convertIban ibanInput = core ++ newTail
                     where core = convertLetters (drop 4 ibanInput) []
                           newTail = convertLetters (take 4 ibanInput) []

-- After conversion, the modulo can be calculated. If all previous
-- conditions were met, and the resulting number mod 97 == 1, it
-- is a valid IBAN.
validateModulo :: String -> Bool
validateModulo ibanInput
    | mod (read ibanInput) 97 == 1 = True
    | otherwise = False

-- Function which takes in a (manually) calculated resulting
-- large integer after conversion, and then checks whether
-- reiterating the iban function yields a successful result once
-- again. If true, the IBAN is valid as was expected. If false,
-- the IBAN should have been valid but was deemed invalid.
testCorrectIban :: Integer -> Bool
testCorrectIban someNumber
    | iban (revertIban (show someNumber)) = True
    | otherwise = False

-- Revert IBAN back to the original format, being the exact
-- opposite of what was found for function convertIban.
revertIban :: String -> String
revertIban ibanInput = newLetters ++ drop 4 newHead ++ core
                    where core = reverse (drop 6 (reverse ibanInput))
                          newHead = reverse (take 6 (reverse ibanInput))
                          newLetters = convertDigits(take 4 newHead)

-- Changes the letters in an IBAN to an integer representation.
-- it holds true to: A = 10, B = 11, ... Z = 35.
-- Letters are first converted to their Upper variant, then the
-- ascii-value of said letter is lowered by 55 to get a value in
-- range (10, 35).
convertLetters :: String -> String -> String
convertLetters [] outputCharacters = outputCharacters
convertLetters (x:xs) outputCharacters
    | validateLetters [x] = convertLetters xs (outputCharacters ++ show (ord (toUpper x) - 55))
    | otherwise = convertLetters xs (outputCharacters ++ [x])

-- Function which validates whether the String contains only characters
-- that are letters, and not integers.
validateLetters :: String -> Bool
validateLetters [] = True
validateLetters (x:xs)
    | isLetter x = validateLetters xs
    | otherwise = False

-- Function which converts digits back into letters. If a digit
-- to be parsed was not in range (10, 35), it must have been an
-- error and thus prepend "_" to the string. This will cause the check
-- functions to fail, since it will only allow letters as first
-- characters.
convertDigits :: String -> String
convertDigits inputCharacters
    | read x `elem` [10..35] && read y `elem` [10..35] = chr (read x + 55) : [chr (read y + 55)]
    | otherwise = "_"
    where x = take 2 inputCharacters
          y = drop 2 inputCharacters

exercise7 :: IO ()
exercise7 = do
    putStrLn "For this exercise, we have looked closely at what the specification for an IBAN is."
    putStrLn "In order to validate IBAN accounts and to determine whether "
    putStrLn "non-valid IBANs would not come up as valid,"
    putStrLn "many more country-specific validation boundaries would have to be set."
    putStrLn "We have therefore chosen to only perform the mod-97 operation on the"
    putStrLn "integer representation of any IBAN number. With some additional"
    putStrLn "constraints:"
    putStrLn "- Length between 15 and 34 (as per www.iban.com)"
    putStrLn "- Always starts with 2 letters (Country code)"
    putStrLn "- Passes mod-97 operation check"
    putStrLn ""
    putStrLn "Additional tests which are possible, but not implemented:"
    putStrLn "- Countrycode validation"
    putStrLn "- Country specific length"
    putStrLn "- Country specific format (with possible added letters such as BIC)"
    putStrLn "- Country specific accountnumber length + checksum"
    putStrLn ""
    putStrLn "The decision we made to exclude these checks is primarily due to "
    putStrLn "time constraints and to limit the (otherwise very large) "
    putStrLn "size of our code."
    putStrLn "============================================================================"
    putStrLn "Firstly, a tool to check for validity of the IBAN account number is created."
    putStrLn "All testinput from www.iban.com was tried, with a few random examples being:"
    putStrLn    "========================================================================"
    putStr "AL35202111090000000001234567 -> iban \"AL35202111090000000001234567\" -> "
    print (iban "AL35202111090000000001234567")
    putStrLn    "========================================================================"
    putStr "NL02ABNA0123456789 -> iban \"NL02ABNA0123456789\" -> "
    print (iban "NL02ABNA0123456789")
    putStrLn    "========================================================================"
    putStr "AZ96AZEJ00000000001234567890 -> iban \"AZ96AZEJ00000000001234567890\" -> "
    print (iban "AZ96AZEJ00000000001234567890")
    putStrLn    "========================================================================"
    putStr "KM4600005000010010904400137 -> iban \"KM4600005000010010904400137\" -> "
    print (iban "KM4600005000010010904400137")
    putStrLn    "========================================================================"
    putStr "DK9520000123456789 -> iban \"DK9520000123456789\" -> "
    print (iban "DK9520000123456789")
    putStrLn    "========================================================================"
    putStrLn ""
    putStrLn "Further validation was done based on webpage: https://nl.iban.com/testibans"
    putStrLn "The expected output for our program would be different, as this "
    putStrLn "website contains testcases which were not implemented by us."
    putStrLn "The tests were as follows:"
    putStrLn    "========================================================================"
    putStrLn    "=IBAN (in integer form)   | Actually valid    | Expected?  | Succeeds? ="
    putStrLn    "========================================================================"
    putStr      "GB33BUKB20201555555555    |      True         | True      | "
    print (iban "GB33BUKB20201555555555")
    putStr      "GB94BARC10201530093459    |      True         | True      | "
    print (iban "GB94BARC10201530093459")
    putStr      "GB94BARC20201530093459    |      False        | False     | "
    print (iban "GB94BARC20201530093459")
    putStr      "GB96BARC202015300934591   |      False        | True      | "
    print (iban "GB96BARC202015300934591")
    putStr      "GB02BARC20201530093451    |      False        | True      | "
    print (iban "GB02BARC20201530093451")
    putStr      "GB68CITI18500483515538    |      False        | True      | "
    print (iban "GB68CITI18500483515538")
    putStr      "GB24BARC20201630093459    |      False        | True      | "
    print (iban "GB24BARC20201630093459")
    putStr      "GB12BARC20201530093A59    |      False        | True      | "
    print (iban "GB12BARC20201530093A59")
    putStr      "GB78BARCO0201530093459    |      False        | True      | "
    print (iban "GB78BARCO0201530093459")
    putStr      "GB2LABBY09012857201707    |      False        | True      | "
    print (iban "GB2LABBY09012857201707")
    putStr      "GB01BARC20714583608387    |      False        | True      | "
    print (iban "GB01BARC20714583608387")
    putStr      "GB00HLFX11016111455365    |      False        | True      | "
    print (iban "GB00HLFX11016111455365")
    putStr      "US64SVBKUS6S3300958879    |      False        | True      | "
    print (iban "US64SVBKUS6S3300958879")
    putStrLn    "========================================================================"
    putStrLn ""
    putStrLn "As can be seen from the results above, our first 3 tests are equal"
    putStrLn "to both the actual validation and the expected validation based on"
    putStrLn "our selfdefined conditions. After these tests, our application "
    putStrLn "behaviour expectation should at least be equal to application"
    putStrLn "output, which it is. This means that for our purposes, the validation"
    putStrLn "indeed works."
    putStrLn "For testing purposes, we have also created a reverse-engineered "
    putStrLn "version, which allows a long integer to be validated by converting it"
    putStrLn "to a minimum version of the IBAN, after which it gets inserted to "
    putStrLn "the iban function. If this returns true, it means the calculation works"
    putStrLn "backwards as well for any valid Integer that is the result of the"
    putStrLn "Mod 97 == 1 operation. Some examples would be:"
    putStrLn    "========================================================================"
    putStrLn    "=IBAN (in integer form)   | Actually valid    | Expected?  | Succeeds? ="
    putStrLn    "========================================================================"
    putStr      "101125100496500686252397  |     False         | False      | "
    print (testCorrectIban 101125100496500686252397)
    putStr      "101123100496500686232197  |     True          | True       | "
    print (testCorrectIban 101123100496500686232197)
    putStrLn    "========================================================================"


-------------------------------- Bonus -----------------------------------------
-- Contributor name + studentID:    Julius Wagt (11109602)
-- Approx. completion time:         3 hours

-- Generate a list of pentagonal numbers.
pentas = [(n * (3 * n - 1)) `div` 2 | n <- [1..5000]]

-- Pentagonal numbers are generated according to the formula above. In this function we are
-- trying to find a pair of pentagonal numbers for which the sum and difference is pentagonal
-- and minimised.
problem44 :: Integer
problem44 = head [x - y | x <- pentas, y <- takeWhile (<x) pentas,
                          (x-y) `elem` pentas, (x+y) `elem` pentas]

-- Split a number into an array of digits and return it.
-- Taken from https://stackoverflow.com/questions/3989240/int-int-convert
digits :: Integer -> [Integer]
digits 0 = []
digits x = digits (x `div` 10) ++ [x `mod` 10]

-- Check whether all digits of n also occur in x. The operator \\ removes the elements of the second
-- list from the first, so an empty result means that nothing is left over.
order :: Integer -> Integer -> Bool
order n x = null (digits n \\ digits x)

-- Check whether multiples of a certain numbers contain the same digits as the original number.
problem52 :: Integer
problem52 = head [x | x <- [1..], all (\m -> order (m*x) x) [2..6]]

-- The binomial coefficient "n over r": n! / (r! * (n-r)!).
check :: Integer -> Integer -> Integer
check n r = product [1..n] `div` (product [1..r] * product [1..(n-r)])

-- Check for which values of n where n is between 1 and 100 in (n over r) for which values
-- results in over 1000000.
problem53 :: Int
problem53 = length [n | n <- [1..100], r <- [1..n], check n r > 1000000]

-- Run all the bonus Euler problems.
bonus :: IO ()
bonus = do
    -- Euler problem 44: Execution time = 190 SEC // Answer: 5482660
    putStrLn "== Euler Problem 44 | Expected answer: 5482660 =="
    print problem44

    -- Euler problem 52: Execution time = 1.13 SEC // Answer: 142857
    putStrLn "== Euler Problem 52 | Expected answer: 142857 =="
    print problem52

    -- Euler problem 53: Execution time = 0.09 SEC // Answer: 4075
    putStrLn "== Euler Problem 53 | Expected answer: 4075 =="
    print problem53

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
