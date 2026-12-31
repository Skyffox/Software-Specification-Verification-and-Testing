module Lab5 where

import Control.Monad (filterM)
import Data.List
import System.IO (hSetEncoding, stdout, utf8)
import System.Random
import Test.QuickCheck

import Lecture5


-------------------------------- Exercise 1 ------------------------------------
-- Main contributor names:          Julius Wagt
-- StudentIDs:                      (11109602)
-- Approx. completion time:         4 hours

-- The fast modular exponentiation for this exercise is exM in Lecture5.hs. It takes the modulo
-- after every multiplication, so the numbers stay small.
-- Performance testing is done with Criterion, see Bench.hs.

-- Limited scope generator for bases and exponents.
genLimitedIntegers :: Gen Integer
genLimitedIntegers = abs <$> (arbitrary :: Gen Integer) `suchThat` (>1000)

-- Even smaller numbers for a modulo.
genLimitedIntegersModulo :: Gen Integer
genLimitedIntegersModulo = abs <$> (arbitrary :: Gen Integer) `suchThat` (>100)

-- Check if the outcome of two functions are the same.
checkSameAnswer :: Integer -> Integer -> Integer -> Bool
checkSameAnswer x y z = expM x y z == exM x y z

-- Explain the performance benchmark and the quickCheck property.
exercise1 :: IO ()
exercise1 = do
    putStrLn "In Lab5.html you can see the results of our performance benchmarks, read the \
        \comments in Bench.hs to"
    putStrLn "see how to recreate these results. We have chosen for 3 sets of random: bases, \
        \exponents and modulos."
    putStrLn "We did this in order to show how the execution time of the exM function stays \
        \consistent"
    putStrLn "(in polynomial time), compared to the expM function. The last line is an extreme \
        \example showing the"
    putStrLn "exM function is still faster even for much greater numbers."
    putStrLn ""
    putStrLn "For our quickCheck property we checked whether the outcomes of both functions are \
        \the same."
    quickCheck $
        forAll genLimitedIntegers $ \x ->
        forAll genLimitedIntegers $ \y ->
        forAll genLimitedIntegersModulo $ \z -> checkSameAnswer x y z
    putStrLn ""


-------------------------------- Exercise 2 ------------------------------------
-- Main contributor names:          Julius Wagt, Xavier van Dommelen
-- StudentIDs:                      (11109602, 11321458)
-- Approx. completion time:         3 hours

-- Check if a number is a composite number if it is not a prime number.
composites :: [Integer]
composites = [x | x <- [4..], not (prime x)]

-- We test our composites function if there is any number from 2 to n-1 that can divide the number.
testComposites :: Integer -> Bool
testComposites n = any (\x -> nthComp `mod` x == 0) [2..(nthComp-1)]
    where
        nthComp = composites !! fromInteger n

-- Create a generator to test the composites function.
genLimitedInts :: Gen Integer
genLimitedInts = abs <$> (arbitrary :: Gen Integer) `suchThat` (>1)

-- Explain quickCheck property.
exercise2 :: IO ()
exercise2 = do
    putStrLn "We test our composites function if there is any number from 2 to n-1 that can \
        \divide the number."
    putStrLn "Another way to test the composites function would be to directly test the validity \
        \of the factors"
    putStrLn "function from Lecture5.hs."
    quickCheck $ forAll genLimitedInts testComposites
    putStrLn ""


-------------------------------- Exercise 3 ------------------------------------
-- Main contributor names:          Julius Wagt, Xavier van Dommelen
-- StudentIDs:                      (11109602, 11321458)
-- Approx. completion time:         4 hours 45 minutes

-- Calculates the n-th composite number that fools the Fermat's primality check
-- for a given k, where k indicates the amount of times the
-- primality checks a random number before determining if its a possible prime
least_fool :: Int -> IO Int
least_fool k = least_fool' k 0

-- Performs recursively the Fermat's primality check for the n-th composite
-- number, where n increases with 1 each time it is supposed to pass.
-- The recursion stops when it gives a false positive (fools) the
-- Fermat's primality check and then return n. It is fooled when the check
-- says its a prime.
least_fool' :: Int -> Int -> IO Int
least_fool' k n = do
    freeM <- primeTestsF k (composites !! n)
    if freeM
        then return n
        else least_fool' k (n + 1)

-- Calculates the average amount of runs that are needed to encounter a false
-- positive for the Fermat's primality check using composite numbers
-- when done n times for a given k, where k indicates the amount of times the
-- primality checks a random number before determining if its a possible prime
least_fool_test_k :: Int -> Int -> IO Int
least_fool_test_k k n = do
    res <- least_fool_test_k' k n 0
    return (res `div` n)

-- Calculates the total amount of runs that are needed to encounter a false
-- positive for the Fermat's primality check using composite numbers
-- when done n times for a given k, where k indicates the amount of times the
-- primality checks a random number before determining if its a possible prime
least_fool_test_k' :: Int -> Int -> Int -> IO Int
least_fool_test_k' k n total = do
    if n == 0
        then return total
        else do
            x <- least_fool k
            least_fool_test_k' k (n - 1) (total + x)

-- WARNING the run time of the tests can take a couple of seconds (the k = 3 test)
-- so dont worry when it takes a bit
exercise3 :: IO ()
exercise3 = do
    happyFool1 <- least_fool_test_k 1 100
    happyFool2 <- least_fool_test_k 2 100
    happyFool3 <- least_fool_test_k 3 100
    putStrLn "Test that determines the average n-th composite number for a given k"
    putStrLn "that fools the Fermat's primality check for 100 runs"
    putStrLn $ "Average n-th composite number for k = 1: " ++ show happyFool1
    putStrLn $ "Average n-th composite number for k = 2: " ++ show happyFool2
    putStrLn $ "Average n-th composite number for k = 3: " ++ show happyFool3
    putStrLn "\n From the previous tests we can see that when k is higher the chance"
    putStrLn "that the check gets fooled becomes lower (it gets fooled on average on a higher \
        \n-th composite number)."
    putStrLn "We can explain this because we know that when k increases we perform more random \
        \checks."
    putStrLn "When performing more random checks the chance becomes lower that a false positive \
        \gets through"
    putStrLn "so when increasing k the chance that it gets fooled gets lower so it will take on \
        \average longer before it gets fooled."


-------------------------------- Exercise 4 ------------------------------------
-- Main contributor names:          Julius Wagt, Xavier van Dommelen
-- StudentIDs:                      (11109602, 11321458)
-- Approx. completion time:         3 hour 45 minutes

-- Generates an infinite list of carmichael numbers; function was given in the exercise.
carmichael :: [Integer]
carmichael = [ (6*k+1)*(12*k+1)*(18*k+1) |
    k <- [2..],
    prime (6*k+1),
    prime (12*k+1),
    prime (18*k+1) ]

-- Calculates the n-th carmichael number that fools the Fermat's primality check
-- for a given k, where k indicates the amount of times the
-- primality checks a random number before determining if its a possible prime
cam_least_fool :: Int -> IO Int
cam_least_fool k = cam_least_fool' k 0

-- Performs recursively the Fermat's primality check for the n-th carmichael
-- number, where n increases with 1 each time it is supposed to pass.
-- The recursion stops when it gives a false positive (fools) the
-- Fermat's primality check and then return n. It is fooled when the check
-- says its a prime.
cam_least_fool' :: Int -> Int -> IO Int
cam_least_fool' k n = do
    freeM <- primeTestsF k (carmichael !! n)
    if freeM
        then return n
        else cam_least_fool' k (n + 1)

-- Calculates the average amount of runs that are needed to encounter a false
-- positive for the Fermat's primality check using carmichael numbers
-- when done n times for a given k, where k indicates the amount of times the
-- primality checks a random number before determining if its a possible prime
cam_least_fool_test_k :: Int -> Int -> IO Int
cam_least_fool_test_k k n = do
    res <- cam_least_fool_test_k' k n 0
    return (res `div` n)

-- Calculates the total amount of runs that are needed to encounter a false
-- positive for the Fermat's primality check using carmichael numbers
-- when done n times for a given k, where k indicates the amount of times the
-- primality checks a random number before determining if its a possible prime
cam_least_fool_test_k' :: Int -> Int -> Int -> IO Int
cam_least_fool_test_k' k n total = do
    if n == 0
        then return total
        else do
            x <- cam_least_fool k
            cam_least_fool_test_k' k (n - 1) (total + x)

-- Calculates the n-th carmichael number that fools the Miller-Rabin primality check
-- for a given k, where k indicates the amount of times the
-- primality checks a random number before determining if its a possible prime
least_miller_fool :: Int -> IO Int
least_miller_fool k = least_miller_fool' k 0

-- Performs recursively the Miller-Rabin primality check for the n-th carmichael
-- number, where n increases with 1 each time the check correctly says it is not
-- a prime. The recursion stops when the check is fooled, and then returns n.
least_miller_fool' :: Int -> Int -> IO Int
least_miller_fool' k n = do
    freeM <- primeMR k (carmichael !! n)
    if freeM
        then return n
        else least_miller_fool' k (n + 1)

-- Calculates the average amount of runs that are needed to encounter a false
-- positive for the Miller-Rabin primality check using carmichael numbers
-- when done n times for a given k, where k indicates the amount of times the
-- primality checks a random number before determining if its a possible prime
mil_least_fool_test_k :: Int -> Int -> IO Int
mil_least_fool_test_k k n = do
    res <- mil_least_fool_test_k' k n 0
    return (res `div` n)

-- Calculates the total amount of runs that are needed to encounter a false
-- positive for the Miller-Rabin primality check using carmichael numbers
-- when done n times for a given k, where k indicates the amount of times the
-- primality checks a random number before determining if its a possible prime
mil_least_fool_test_k' :: Int -> Int -> Int -> IO Int
mil_least_fool_test_k' k n total = do
    if n == 0
        then return total
        else do
            x <- least_miller_fool k
            mil_least_fool_test_k' k (n - 1) (total + x)

-- WARNING the run time of the tests can take a couple of seconds (the k = 3 test)
-- so dont worry when it takes a bit
exercise4 :: IO ()
exercise4 = do
    camHappyFool1 <- cam_least_fool_test_k 1 100
    camHappyFool2 <- cam_least_fool_test_k 2 100
    milHappyFool1 <- mil_least_fool_test_k 1 100
    milHappyFool2 <- mil_least_fool_test_k 2 100
    putStrLn "We now first test the Fermat's primality check using carmichael numbers"
    putStrLn "This test is done again by computing 100 runs and calculating the average n-th \
        \carmichael number for which a false positive is given for a given k."
    putStrLn $ "Average n-th carmichael number for k = 1: " ++ show camHappyFool1
    putStrLn $ "Average n-th carmichael number for k = 2: " ++ show camHappyFool2
    putStrLn "\nWe see that in both cases the Fermat's primality check gets fooled on the first \
        \carmichael number."
    putStrLn "The reason that this occurs has to do with that the Fermat's little theorem states \
        \that if p is a prime number,"
    putStrLn "then for any integer b, the number (b^p) - b is an integer multiple of p. The \
        \problem with this is that"
    putStrLn "the carmichael numbers also satisfy this property, so it does not matter which \
        \random base b the Fermat's test uses it will"
    putStrLn "always say it is a prime number"
    putStrLn "Knowing this property helps us test the Fermat's primality check, because we know \
        \that each of these carmichael numbers passes the test, so if we want to test other \
        \properties we could ignore these numbers to search for other possible problems."
    putStrLn "\nNow we test the Miller-Rabin primality check using carmichael numbers"
    putStrLn "For this experiment we compute 100 runs and calculate the average n-th carmichael \
        \number for which a false positive is given for a given k."
    putStrLn $ "Average n-th carmichael number for k = 1: " ++ show milHappyFool1
    putStrLn $ "Average n-th carmichael number for k = 2: " ++ show milHappyFool2
    putStrLn "We see that the Miller-Rabin primality check does not get fooled immediately by the \
        \carmichael numbers in contrast to the Fermat's primality check."


-------------------------------- Exercise 5 ------------------------------------
-- Main contributor names:          Joey
-- StudentIDs:                      11057122
-- Approx. completion time:         6 hours

-- Square x repeatedly, and double d along with it to count the steps.
-- Do following while d doesn't become n-1.
-- 1 - x = (x*x) % n.
-- 2 - If (x == 1) return false.
-- 3 - If (x == n-1) return true.
while :: Integer -> Integer -> Integer -> Bool
while x n d
    | d == n-1 = False
    | x == 1 = False
    | x == n-1 = True
    | otherwise = while (x*x `mod` n) n (d*2)

-- Applies the miller test by picking a random integer a in the range [2, n - 2]
-- and calculate a^d mod n to loop at most r-1 times to check for composites or probably prime.
mrLoop :: Integer -> Integer -> IO Bool
mrLoop n d = do
    a <- randomRIO(2, n-2)
    let x = exM a d n
    if (x==1) || (x == (n-1))
       then return True
       else return $ while (x*x `mod` n) n d

-- Writes n - 1 as 2^r * d with d odd, by factoring out powers of 2, and returns d. Call it
-- with n - 1.
findD :: Integer -> Integer
findD d
    | even d = findD (d `div` 2)
    | otherwise = d

-- https://en.wikipedia.org/wiki/Miller%E2%80%93Rabin_primality_test
-- https://www.geeksforgeeks.org/primality-test-set-3-miller-rabin/
-- It returns false if p is composite and returns true if n is probably prime.
-- k is an input parameter that determines accuracy level.
-- Higher value of k indicates more accuracy.
mrPrimaltyCheck :: Integer -> Integer -> IO Bool
mrPrimaltyCheck k p
    | p < 2     = return False
    | p == 2    = return True
    | even p    = return False
    | otherwise = loop k
    where
        -- Loop k times, only returns true if all millerTests have passed.
        loop 0 = return True
        loop v = do
            value <- mrLoop p (findD (p-1))
            if value
                then loop (v-1)
                else return False

-- I interpreted the exercise wrongly so I have made another primality check
-- function instead of using the one in the Lecture5.hs. So I will test the
-- numbers with both functions.
exercise5 :: IO ()
exercise5 = do
    putStrLn "Exponents p of Mersenne primes 2^p - 1, found on \
        \https://en.wikipedia.org/wiki/Mersenne_prime"
    putStrLn "and checked with the two primality check functions. These exponents are always \
        \prime themselves."

    b <- mrPrimaltyCheck 1 17
    putStrLn $ "mrPrimaltyCheck n=17, k=1: " ++ show b
    -- True
    b <- mrPrimaltyCheck 10 17
    putStrLn $ "mrPrimaltyCheck n=17, k=10: " ++ show b
    -- True
    b <- mrPrimaltyCheck 1 9689
    putStrLn $ "mrPrimaltyCheck n=9689, k=1: " ++ show b
    -- True
    b <- mrPrimaltyCheck 10 9689
    putStrLn $ "mrPrimaltyCheck n=9689, k=10: " ++ show b
    -- True
    b <- mrPrimaltyCheck 1 6972593
    putStrLn $ "mrPrimaltyCheck n=6972593, k=1: " ++ show b
    -- True
    b <- mrPrimaltyCheck 10 6972593
    putStrLn $ "mrPrimaltyCheck n=6972593, k=10: " ++ show b
    -- True

    b <- primeMR 1 17
    putStrLn $ "primeMR n=17, k=1: " ++ show b
    -- True
    b <- primeMR 10 17
    putStrLn $ "primeMR n=17, k=10: " ++ show b
    -- True
    b <- primeMR 1 9689
    putStrLn $ "primeMR n=9689, k=1: " ++ show b
    -- True
    b <- primeMR 10 9689
    putStrLn $ "primeMR n=9689, k=10: " ++ show b
    -- True
    b <- primeMR 1 6972593
    putStrLn $ "primeMR n=6972593, k=1: " ++ show b
    -- True
    b <- primeMR 10 6972593
    putStrLn $ "primeMR n=6972593, k=10: " ++ show b
    -- True
    b <- primeMR 1 82589933
    putStrLn $ "primeMR n=82589933, k=1: " ++ show b
    -- True
    b <- primeMR 10 82589933
    putStrLn $ "primeMR n=82589933, k=10: " ++ show b
    -- True

    putStrLn "\nChecks on numbers that are not prime"
    b <- mrPrimaltyCheck 1 21
    -- False
    putStrLn $ "mrPrimaltyCheck n=21, k=1: " ++ show b
    b <- mrPrimaltyCheck 1 9691
    -- False
    putStrLn $ "mrPrimaltyCheck n=9691, k=1: " ++ show b
    b <- mrPrimaltyCheck 1 6972595
    putStrLn $ "mrPrimaltyCheck n=6972595, k=1: " ++ show b
    -- False
    b <- mrPrimaltyCheck 1 82589935
    putStrLn $ "mrPrimaltyCheck n=82589935, k=1: " ++ show b
    -- False

    b <- primeMR 1 21
    putStrLn $ "primeMR n=21, k=1: " ++ show b
    -- False
    b <- primeMR 1 9691
    putStrLn $ "primeMR n=9691, k=1: " ++ show b
    -- False
    b <- primeMR 1 6972595
    putStrLn $ "primeMR n=6972595, k=1: " ++ show b
    -- False
    b <- primeMR 1 82589935
    putStrLn $ "primeMR n=82589935, k=1: " ++ show b
    -- False

    putStrLn "\nExponents p up to 130 for which 2^p - 1 is a (Mersenne) prime number"
    putStrLn "Expected output: [2,3,5,7,13,17,19,31,61,89,107,127]"
    mersenne1 <- filterM (\p -> mrPrimaltyCheck 10 (2^p - 1)) (takeWhile (<= 130) primes)
    putStrLn $ "mrPrimaltyCheck: " ++ show mersenne1
    mersenne2 <- filterM (\p -> primeMR 10 (2^p - 1)) (takeWhile (<= 130) primes)
    putStrLn $ "primeMR:         " ++ show mersenne2

    -- We can see from the result that the primality test results in true for
    -- prime numbers, even for a different k value (more accuracy), and that it
    -- finds the Mersenne primes. The numbers that are not prime normally result
    -- in false in the first iteration already.
    putStrLn "\nDone"


-------------------------------- Exercise 6 ------------------------------------
-- Main contributor names:          Niels Zwemmer
-- StudentIDs:                      (11025980)
-- Approx. completion time:         2 hours

-- Function taken from Lab1 to serve as a positive number generator for QuickCheck.
genPositiveIntegers :: Gen Integer
genPositiveIntegers = abs <$> (arbitrary :: Gen Integer) `suchThat` (> 0)

-- Function taken from the Lab5 pdf.
tree1 n = grow (step1 n) (1,1)
step1 n (x,y) = if x+y <= n then [(x+y,x),(x,x+y)] else [] -- step function

-- Function taken from the Lab5 pdf.
tree2 n = grow (step2 n) (1,1)
step2 n (x,y) = if x+y <= n then [(x+y,y),(x,x+y)] else [] -- step function

-- Function which returns a list of pairs up to n that are eachother's coprimes.
coprimesN :: Integer -> [(Integer, Integer)]
coprimesN n = [(x,y) | x <- [1..n], y <- [1..n], coprime' x y]

-- Inspiration was taken from: https://hackage.haskell.org/package/Craft3e-0.1.1.0/src/Chapter14_2.hs
-- Function flattens a tree by going through it step by step, and appending both
-- the left and right branches to its root, represented by its number pair.
-- Every node has either no children or exactly two, so other cases are not handled.
collapse :: Tree a -> [a]
collapse (T x []) = [x]
collapse (T x [T y ys, T z zs]) = collapse (T y ys) ++ [x] ++ collapse (T z zs)

-- Functions which are used by quickCheck. Performs the comparison of the
-- sorted result of the collapsed tree, and the self-made coprimesN function,
-- for which the description can be found above.
testTree1QC n = sort (collapse (tree1 n)) == coprimesN n
testTree2QC n = sort (collapse (tree2 n)) == coprimesN n

exercise6 :: IO ()
exercise6 = do
    putStrLn "Exercise 6:"
    putStrLn "We can check whether the collapsed tree, meaning the list of all number pairs in a \
        \tree,"
    putStrLn "is equal to the output of a self-defined function coprimesN."
    putStrLn "This self-defined function generates pairs of coprimes up until n."
    putStrLn "By comparing these function outputs, it should always yield true for an equality \
        \test,"
    putStrLn "provided that indeed the pairs for both functions are equal."
    quickCheck $ forAll genPositiveIntegers testTree1QC
    quickCheck $ forAll genPositiveIntegers testTree2QC


-------------------------------- Exercise 7 (Bonus) ----------------------------
-- Main contributor names:          Niels Zwemmer
-- StudentIDs:                      (11025980)
-- Approx. completion time:         8 hours (excluding wait time for prime number generation)

-- Check RSA with the first n Mersenne primes from Lecture5.hs as the message. Only 25 are
-- defined there, so a larger n gives an empty list.
testAllMers :: Integer -> [Bool]
testAllMers n = [verifyRSA (mers x) | n < 26, x <- [1 .. n]]

-- Check that decoding an encoded message gives the original message back. The two primes
-- are fixed and very large, because their product must be larger than the message.
verifyRSA :: Integer -> Bool
verifyRSA m
    | coprime p q = rsaDecode privateKey (rsaEncode publicKey m) == m
    | otherwise = False
    where
        p = 766863361035395974020628760613064801216780135102906662312364448560532254376033924179453599126151578657649492231926923767002280631413313203646730398130808841897626314673368082354979501044172360307875240004325385375643472396592786553219709213472924817722876157882776509472184649133114386241404171402992389357507308969255539792205761941383347377194104153922247473953736821299179705607061361850863378071562355053307485393010753222814716509516054611666855157258564208918397266947287094759591564654814086542617498796165115002072225814941915505298032302295269509747822468788725709744952340982176173452178891218660184664893900934707766845081736383623946742636573790185111176340372195117026145099358092294949956333190738143042057856301194190808312530363672323154296627173306955745258492345902215150845163336669861357280667269521901125312872377712424440535991846688372447707098249287786922080615558731763884995901630581470686774884768474523955684571150267468396664068462756980607512130729230692814978728967159020225351449176460219049435733227840218681994960347685352882043949121889075157160380042362518754487115890743077152787839717251930208021236675607781796236332999582056309435601751058244037869623383862155149013994973828323112102416718870084750711653427450788499827289003195167136923677972360422738865409043285549690357154404231069548672938093843438992420317259563812419104190228705161871427422853097665582471535899800220254552102677685252256071553908320507402866352582144439067430035909949365813714787792483069703859972882259839234795376717802367458239827230016777086584345807182745042683933137868657263227207631416995100350626035081154694746180765106845992763999556347650182836382041051976621893080914551095426209272087185212574836366584552309343801399557730775273567637513678492939008079199519369518215946736293886385504973548801255439727772750663880271648613210713019192324839828788666412283052582059300615656109403580506834893841804857877847831644269345304823867084988387549930771487413383811030530284407990553727821030713641670294588607927693051449455476986891120525091968206355386843358785146560995326723052641881011649373257850111303225370907750065599983844089823568447095189604641032966278324236779371717406365610619479784942789961138676519160221119792769256357418684064452949604847812054599409834624705042946000512568561262248118494512395055720293592835585340692671319040598679584900491357550962822552026210613550980203528093011273899433939371979118519017155700564633754393478896602029403504777796370301378643195322012208633873492809224804507346688849920398729942794169313221990305208229796643075268637841807354388790776532401103289044420835657083649122452521267243131307108359815977846945317763351588252561262616940476247283666585333393171865287955065766600101506906477609759900855296397350735772631418770981415509374258392768621178342931076345453757565537019401142576031360656730015608963513965620842283582161616165857607518786654276746685460885915910882261263670088526744656647041998640597096379471942310078881122211458408834812313621177685619213864479176082170792210967531141491447428613409694882592982790486428540015945899493737601895935726454477624578541274166332490990784709657408033285756386543511211995401966357559388212399705939381506417413555982540662038012738761281085407088811344324993540590667471182787581439028581269091858577872413301586997529472586854546002362782807900873729749434451453347053929427800535573074548876410931391821725606644669053608735945738169992738537478012423005492777003119795399561205185435878005153672835175673315446415178624343237375877370360679142161777627850628297057967249094228737995210297139580555807376514265183390230407461116027165026902864886149576004615673120086938131751292582082183748476979203668939644837449513880482711904050519437253094551425571823528097990285776801168564501454084979608441539444277656606589218650765122813436868071104462062184093750881506435405623535507169880561687190373524227040078961496498478881645794968827980085621512684173096639783675502772389484299623656261878808139812997957667450019435537402076633139482904549061629797035088282437635350551226991980478026388860609349280878068981511560988750360696513472413907393922324962128707647532924987890612628282239408649581891680611486840879360662049508257095901629536274066395416663157208456305548691981968052049869150659351040315109584256015308295745850024564929652382197178100274943825853232464984470403649704122424823624655086974581896780551900569094041511505949453319700841803736083499403857110248373851480285792943601204098481477407402391600657394939654888441546944802535057308189318369711889902828807200713807966223052512400652874287115429760260041996382523520827275889600049962138359053652966226193915588937295892453222158315038929542507595730829182516272828974607655378315710269671753205175887899537639908666291782174371313308579433763575731805868049083369299401691439427825812954220390836856697731691
        q = 620256452977545037131774766845547851441225222731827073060858020596222629621477376461551584130965758943646991922192975401435738982125188904350610128357967556807486408914319885188730604937769466108213729553035579048944483253377482547561066125493327732714813336742758983928003260923703445547431506161997226696650601624725764044891511649210358352710713661673205240055589763575385423627784194331702304267549483233941968506797990341265480195481148774083317766797279809121670956651032083049834483821058204848099472777981500383004914540470761453227139896513652243188303150584832382975842709249664709803966710345686339591307933551333615049984224933972611432968719956749428569213050452428246743291809075705892477652758978469741779754488225174526128580498816547470130051768232450591743198249657365444701126246612151667057015979706823908451460833145137782927561334582151630901428852248206890902749543259956433825412958098759366242013961604282285857070584366193293435773388429458660465721047100650499306151436472009163749888156460324212133760554845056454483172811003663816010226279504278166404535904949702095626251652068765504499894113509653546394598153508239950521615800446445536325167028986909310637913011528936308287059683225409066910931054155256695382350577229931922419689711243552325167018740930629071326419882420206153589449162433123626678612739352336465219694917648697613973188502820180861933764435640628452363770947083910342453350270805491340478037162919944934324742851966822480608624017996651853946047396649271004399014750845984611691171250852196231518826241858246256514673962306687006796355251868331728195981306292024064530834651781238623483770707085900535257846523250724367452942743302805311257550603272585947690494431086154277581072229016541486645671058718247940962518235511058682760558025655150124872000856414267252865722613960308952027450210413614531101761314447291658605249967706677819201644154875703166074613144692593310927397183368703330347043735256995058657638582819969360922858044725905273200834972617600021072759391070069111075630170759526672284470636354216846908869945658904047760489333195325463512290906513155279670328713471998952862836094296446134413967616395906873093493226731678920502120414938580629962524836022973385401704889439114348990726707053956783936597500284543492369458829708663633092803272655604122219985522415933609604426683594850924698899111952606409038529484661920978040721334044240028507564188357101795797819303126334412136732133805239754809573492454013274594087724611374608930498211360195697698850864071319375997788581933468293622393886171636925628182837477694728952002423917327800798368149418161655670374229442166699848952156635088647477824141458954707127258859842223233485427980789546572301783238307128692624384549329076561714899623591131859759309618968602749413169764633090154150324482021032232679221054642263775145357894888980128983115555617925587537369213752227265951194770588984986524407182162517872255288516380571201841884835164289273964778247521388488256732568366818212315125909865574413445108330030978173648335219704608355453347546760254016528969660024073929614866325075277865511422133628162676249230371810405829462934083259490771041694349628432844857698377479041083916445843268644929129742577513898998413561579709717411453489997895580644961474752169498378311393424182865223761300522460138898728300093295333313083182042526042724841146303360218556640638901232383655649223609743803063655943610587863458905522163579093888945577094090218862068593419039638781235422565174082917306062865477666945972909734097047404230122549274512856925534666658201149023606773486703060778375434779053125308400261897261651220435509321339368950534221693205225580368777397842938478576138000244460825321488956139693635809591958985183247634554477965938335774794763220749301809843657485248288403373110938135850102790381901103787556851701969879032221009206747766942369339069589453048544295990932676797995405308869440192299544878439225628449898131980385252485225368670860668868474382886288475787654165875251100082774561633251107183855970413101358514880947921797043028256369512175460174080111537641124001343209883556945161706259990505343434309027118227835074553616506558333630860557606554780750311036402091549771764255499180434763115974751557516699142615434277172413366688005370783070199712752044514994852444611534447210005589372666771957550506605797401506638003936557572519068574103287875555754143133814401220707273183710255189638192653978576009043235472628981442431375581124940588093170088012084959930630557816714943019416086058058472704704716551360405346289379006266494379437695851054383854723997183521298035377315566815467801320691031225257767888485476503804079202297633456508370109306817939021541626042228501934464250744470567720595676117331539737001507958005839448951290369967669877001696219730502191848153881611790123656104669402164614345714309054806557938511250330910516944159793548508306373520476238389862834633428307167
        privateKey = rsaPrivate p q
        publicKey = rsaPublic p q

-- For this exercise, I followed the steps described here:
-- https://simple.wikipedia.org/wiki/RSA_algorithm
exercise7 :: IO ()
exercise7 = do
    putStrLn "First, I used the wikipedia example to find if my implementation of the RSA \
        \algorithm works."
    putStr "p = "
    let p = 61
    print p
    putStr "q = "
    let q = 53
    print q
    putStr "n = p * q: "
    let pqN = p * q
    print pqN
    putStrLn "Checking for (co)primality for these numbers is very easily done,"
    putStrLn "as they are only small:"
    putStr "p = prime?: "
    print $ prime p
    putStr "q = prime?: "
    print $ prime q
    putStr "p and q = coprime?: "
    print $ coprime p q
    putStrLn "The totient for n ((p-1)(q-1)) can be calculated to be:"
    print $ totient pqN
    putStrLn "This totient is used for the creation of the keypair."
    putStrLn "The public key exponent is denoted: e. To calculate this:"
    putStrLn ">> public key: (e, n) (with e = co-prime of the totient, > 1): "
    let publicKey = rsaPublic p q
    print publicKey
    putStrLn "then, to find the private key component (d):"
    putStrLn ">> private key: (d, n)"
    let privateKey = rsaPrivate p q
    print privateKey
    putStrLn "The public key is shared with someone."
    putStrLn "To then encrypt a message (M), one would use an agreed-upon"
    putStrLn "padding scheme to convert the message to a number (m) smaller than n."
    putStrLn "For this example, I chose m to be 123. It can then be encrypted:"
    let m = 123
    let c = rsaEncode publicKey m
    print c
    putStrLn "Finally, storing the result from this encryption into a new variable (c),"
    putStrLn "we can use this c as input for the decoder, which uses the private key."
    let mDecoded = rsaDecode privateKey c
    print mDecoded
    putStrLn "The resulting value (mDecoded) after decryption should then be equal to m once again."
    putStrLn "This can easily be verified:"
    putStrLn "m == mDecoded ?"
    print $ m == mDecoded

    putStrLn "I then used a python script to generate two random 4096 bit primes for p and q, by \
        \modifying the code"
    putStrLn "here: https://www.geeksforgeeks.org/how-to-generate-large-prime-numbers-for-rsa-algorithm/"
    let p = 844530222430626100265123884892748617910457277005354037288348808490828994420074527647529741116511966916212841645961462025181650948415375971839800296501069346130166400794516045921576575043197794627158829585320989496714395121633369308557258674947805907639306562397840475211730483277653840993126837183264533510320150038782173089550207685744470772409945542057943614128140666103550994758303390883634829101060802810059987205762695278819958497897084822546709546867222674993728324645115011930168615757596005455981887399154881674196800478121666226279755369779129039612347779537775862069252219463605465012133322077043076236723869033847433317288562773845898612250967538771998016361754532738593165381276968085458316740163285578422046406443120396278904883258005324420174554689651280496989698445789471923444232959197773299176758077402132762254556365964372224475765054303312637007407272071215854423607242240801559522850194491368360455060602617836059427967755780056756680922923795746925571245683198669042489168291763119956498937151166862297415384328431341116238588398324034771582255686449032686906770840175118802079958118591490526022722029053071604601840973077246133103542102579318579951804752874586021195504210061410213648519439680860966460195968423
    let q = 737064595164201286401298055372183082109418365347429943855370946035802098778855029177359582770888442025223077398058103193480402277727408729378031173397221906526643373865030079301881519035852058172070841342592906729699287356539305054330074165668173876417992332310707215645806355518092732938731495526113690556464202052980058479534922859620998626797241406584706627342856661259687236472285309615342246516723222885422692491173315303182766627435854047502089984040638265938078707370074371751489873962783818887502971520684716425149414448431685308606465769504988750226592598762519112588618480474296512781242880060164701985082359574071828648647493643782004406137257442821210849236801342439906875793250929206600858107332068669957259400445421438665316323377009339828749988014810797301701209731577216178910986437847055693069539600514325379722098766498281557565443624271204517216887883619068390623877544628014757899534910220360350638198203857925202816149132636984581118436222251260505823976073865929030140080451353534908608706199787984728134574596977498059750178590000952245617361284811740733112916288159723867006157780946976407712027401093714334354709452756619490126505588841147310866392504252973698718642958629976623229471739041140580117463332973
    putStrLn "Please note that these primes already get checked by the Python script for their \
        \Miller-Rabin primality."
    putStrLn "However, using our own created code combined with the provided code from the \
        \assignment, we verify in Haskell"
    putStrLn "once again:"
    putStrLn "Testing for (co)primality probabilistically using Miller-Rabin primality check:"
    putStr "p = prime?: "
    primePCheck <- primeMR 3 p
    print primePCheck
    putStr "q = prime?: "
    primeQCheck <- primeMR 3 q
    print primeQCheck
    putStr "p and q are coprime?: "
    print $ coprime p q
    putStrLn "publickey:"
    let publicKey = rsaPublic p q
    print publicKey
    putStrLn "privatekey:"
    let privateKey = rsaPrivate p q
    print privateKey
    let m = secret
    putStrLn "==================SECRET=================="
    print m
    putStrLn "=========================================="
    let c = rsaEncode publicKey m
    putStrLn "==================ENCODED=================="
    print c
    putStrLn "=========================================="
    let mDecoded = rsaDecode privateKey c
    putStrLn "==================DECODED=================="
    print mDecoded
    putStrLn "=========================================="
    putStrLn "Are m and mDecoded equal?"
    print $ mDecoded == m
    putStrLn "Finally, to check for all possible cases of mers primes in Lecture5.hs,"
    putStrLn "We use two randomly generated 16384-bits primes from the same python script as \
        \before."
    putStrLn "In order to get all 'x' values tested, we define a new function called testAllMers."
    putStrLn "Given some input for x lower than 26, it will verify the RSA encryption/decryption"
    putStrLn "Yields the same results for both m and mDecoded. NOTE: this amount of bits is very \
        \unusual"
    putStrLn "and almost always unnecessary. The reason for these huge prime numbers is that N, \
        \the product of p and q,"
    putStrLn "has to be larger than m, the message to be encrypted."
    print $ testAllMers 25

-- Mainfunction which runs the exercises immediately.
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
