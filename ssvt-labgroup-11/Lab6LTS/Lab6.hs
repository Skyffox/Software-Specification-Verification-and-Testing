module Lab6 where

import Data.List
import Test.QuickCheck

import LTS


-------------------------------- Exercise 1 ------------------------------------
-- Main contributor names:          Niels Zwemmer
-- StudentIDs:                      (11025980)
-- Approx. completion time:         5 hours

-- List of factors to ensure LTS is correct.
-- (if the opposite is true, the LTS can be deemed incorrect)
-- 1) The initial State (at the end of the result of createLTS call) should be
-- equal to the first state in [LabeledTransition].
-- 2) Q is non-empty. (checked individually for all functions).
-- 3) Q and L must be countable. i.e.: only positive numbers starting from 0 for Q.
-- (https://en.wikipedia.org/wiki/Countable_set)
-- 4) All transitions in [Label] (i.e. L) must consist of a cartesian product:
--      Q x (L union tau) x Q with tau !in L
-- In other words: T must be a subset of this cartesian product Q x (L u tau) x Q
-- 5 (sorta)) We thought of the notion of transitions possibly having to be unique.
-- however, this is automatically managed by the code provided to us, and even if
-- multiple of the same transitions exist, the Q x (L u tau) x Q check would filter
-- them out automatically as well. We therefore did not implement this test explicitly.

validateLTS :: LTS -> Bool
validateLTS lts
    | rootCheck && qlc && qtq = True
    | otherwise = False
    where
        rootCheck = validateRoot lts
        qlc = validateQL lts
        qtq = validateQLQ lts

-- Factors 2 and 3: there are states and labels, and no state is negative.
validateQL :: LTS -> Bool
validateQL ([], _, _, _) = False
validateQL (_, [], _, _) = False
validateQL (states, _, transitions, _)
    | all (>= 0) states = True
    | otherwise = False

-- Factor 1: the initial state is the first state in the list.
validateRoot :: LTS -> Bool
validateRoot ([], _, _, _) = False
validateRoot (states, _, _, root)
    | head states == root = True
    | otherwise = False

-- Factor 4: every transition goes from a known state, over a known label or tau, to a known state.
validateQLQ :: LTS -> Bool
validateQLQ ([], _, _, _) = False
validateQLQ (_, [], _, _) = False
validateQLQ (states, labels, transitions, _) = all inProduct transitions
    where
        inProduct (x, label, y) =
            x `elem` states && label `elem` (tau : labels) && y `elem` states

-- Check if all elements of the first list also occur in the second, in any order.
subset :: Eq a => [a] -> [a] -> Bool
subset xs ys = all (`elem` ys) xs

-- In case Q is empty, it fails. Otherwise, if T is not a subset of Q x (L u tau) x Q, it means
-- it is invalid and thus it also fails. Any LTS that fails validateQLQ should also fail
-- validateLTS.
prop_bad_QLQ lts = not (validateQLQ lts) ==> not (validateLTS lts)

-- Q may not be empty, L may not be empty and all values in Q must be countable (positive
-- integers). L must also be countable, but since negative strings do not exist, no explicit
-- check necessary other than needs to contain at least 1 element.
prop_bad_QorL lts = not (validateQL lts) ==> not (validateLTS lts)

-- Check whether an incorrect root also results in a 'False' by validateLTS.
prop_bad_Root lts = not (validateRoot lts) ==> not (validateLTS lts)

exercise1 :: IO ()
exercise1 = do
    putStrLn "For this exercise, we have implemented a system to verify whether a given LTS is \
        \valid"
    putStrLn "according to the specification set by the Tretmans paper."
    putStrLn "The list of factors to ensure a valid LTS (and its opposite being factors for \
        \invalid LTS)"
    putStrLn "can be found in the comments in the code."
    putStrLn "We have thought of three quickCheck tests to test the validateLTS function with \
        \incorrect input:"
    putStrLn "For any bad result of the (T in Qx(L u tau)xQ) check,"
    putStrLn "(meaning for example an empty Q, empty L or T not being a subset of this product)"
    putStrLn "validateLTS should also fail."
    quickCheck prop_bad_QLQ
    putStrLn "Secondly, we tested whether Q is empty or L is empty, or if Q contains negative \
        \numbers. If it does,"
    putStrLn "both this test and validateLTS must fail."
    quickCheck prop_bad_QorL
    putStrLn "Finally, when Q is empty or when the initial state (root) is not equal to the first \
        \element in the states list,"
    putStrLn "it should fail and so should validateLTS."
    quickCheck prop_bad_Root


-------------------------------- Exercise 2 ------------------------------------
-- Main contributor names:          Xavier van Dommelen, Niels Zwemmer
-- StudentIDs:                      (11321458, 11025980)
-- Approx. completion time:         4 hours

genLimitedIntegers :: Gen Integer
genLimitedIntegers = abs <$> (arbitrary :: Gen Integer) `suchThat` (>= 0) `suchThat` (< 10)

genTransitions :: Gen [LabeledTransition]
genTransitions = oneof [finishTrans, appendTrans]
    where finishTrans = do
            state1 <- genLimitedIntegers
            state2 <- genLimitedIntegers
            randomWord <- listOf1 $ elements "ABC"
            return [(state1, randomWord, state2)]
          appendTrans = do
            q <- genTransitions
            r <- genTransitions
            return $ r ++ q

ltsGen :: Gen LTS
ltsGen = do
    trans <- genTransitions
    return (createLTS trans)

-- This function checks whether the generator works. The idea is that we
-- reused the createLTS function, which creates valid LTS.
-- However, since we also wanted to ensure countability, we needed to ensure
-- the states are positive integers. Therefore, we created genTransitions as well.
prop_check_generator = validateLTS

exercise2 :: IO ()
exercise2 = do
    putStrLn "For this exercise, we created a set of generators. Together, they"
    putStrLn "construct a valid LTS using the provided createLTS function."
    putStrLn "To test the validity of the LTS that are generated, we pass a"
    putStrLn "sample to the prop_check_generator function, which in turn"
    putStrLn "calls the validateLTS function previously defined."
    quickCheck $ forAll ltsGen prop_check_generator


-------------------------------- Exercise 3 ------------------------------------
-- Main contributor names:          Julius Wagt
-- StudentIDs:                      (11109602)
-- Approx. completion time:         6 hours

-- Find all the initial transitions of the LTS by comparing every start state
-- with the initial state.
findOnes :: State -> [LabeledTransition] -> [LabeledTransition]
findOnes s [] = []
findOnes s ((a,b,c):xs)
    | s == a    = (a,b,c) : findOnes s xs
    | otherwise = findOnes s xs

-- Find the path from an initial state by comparing the end state of a transition
-- with the start state of another transition.
findPath :: State -> [LabeledTransition] -> [LabeledTransition]
findPath s [] = [(0, delta, 0)]
findPath s ((a,b,c):xs)
    | s == a    = (a,b,c) : findPath c xs
    | otherwise = findPath s xs

-- Start at the end state of the initial transition, then we recursively try to get all
-- the paths from the initial transition.
findAllPaths :: [LabeledTransition] -> [LabeledTransition] -> [LabeledTransition]
findAllPaths [] _ = []
findAllPaths _ [] = []
findAllPaths ((a,b,c):xs) ((x,y,z):ys) = (a,b,c) : findPath c ((x,y,z):ys)
    ++ findAllPaths xs ((x,y,z):ys)

-- Replace the entire transition with just the label of that transition.
makeTraces :: [LabeledTransition] -> [Label]
makeTraces [] = []
makeTraces ((a,b,c):xs) = b : makeTraces xs

-- NOTE: I was not able to create [Trace] as output but the result is now visible with [Label]
-- This function takes some transitions that start in the initial state and creates paths
-- from those transitions, eventually trying to create all traces.
straces :: LTS -> [Label]
straces (states, labels, x, start) = makeTraces (findAllPaths ones new)
    where
        new  = x \\ ones
        ones = findOnes start x

-- Test the straces function by outputting the straces of the coffee implementations.
exercise3 :: IO ()
exercise3 = do
    putStrLn "I will check the traces of the coffee implementations, according to the Tretmans \
        \paper."
    putStrLn "Coffee implementation 1 Expected outcome: [['?coin', '!coffee', 'delta']]"
    print (straces coffeeImpl1)
    putStrLn "Coffee implementation 3 Expected outcome: \
        \[['?button','!coffee','delta'],['?coin','!coffee','delta'],['?tea','!coffee','delta']]"
    print (straces coffeeImpl3)
    putStrLn "Coffee implementation 4 Expected outcome: [['?coin', '!coffee', 'delta']]"
    print (straces coffeeImpl4)
    putStrLn "Coffee implementation 5 Expected outcome: \
        \[['?coin','!coffee','delta'],['?coin','delta']]"
    print (straces coffeeImpl5)
    putStrLn "Coffee implementation 6 Expected outcome: \
        \[['?coin','delta'],['?coin','!coffee','delta']]"
    print (straces coffeeImpl6)
    putStrLn "As we can see these do not correspond, mainly because straces returns a [Label] and \
        \not [Trace]"


-------------------------------- Exercise 4 ------------------------------------
-- Main contributor names:          Julius Wagt
-- StudentIDs:                      (11109602)
-- Approx. completion time:         4 hours

-- Fetch all the end states for a given transition.
getAllTrans :: [LabeledTransition] -> Label -> [State]
getAllTrans [] _ = []
getAllTrans ((a,b,c):xs) t
    | b == tau || b == t = c : getAllTrans xs t
    | otherwise          = getAllTrans xs t

-- Get the end states of all transitions with one of the given labels, or with tau.
-- NOTE: this looks at each label separately and does not follow the trace from the initial state.
after :: LTS -> Trace -> [State]
after _ [] = []
after (states, labels, x, start) (t:ts) = after (states, labels, x, start) ts ++ getAllTrans x t

-- Validating.
exercise4 :: IO ()
exercise4 = do
    putStrLn "The AFTER as well as the OUT and isIOCO were not fully implemented according to the \
        \Tretmans paper"
    putStrLn "We look over all the states immediately instead of looking from each possible state."
    putStrLn "Possible endstates for the coffee implementation after ?coin."
    putStrLn "Coffee implementation 1 Expected outcome: [2]"
    print (coffeeImpl1 `after` ["?coin"])
    putStrLn "Coffee implementation 2 Expected outcome: [2]"
    print (coffeeImpl2 `after` ["?coin"])
    putStrLn "Coffee implementation 3 Expected outcome: [2]"
    print (coffeeImpl3 `after` ["?coin"])
    putStrLn "Coffee implementation 4 Expected outcome: [2]"
    print (coffeeImpl4 `after` ["?coin"])
    putStrLn "Coffee implementation 5 Expected outcome: [2, 4]"
    print (coffeeImpl5 `after` ["?coin"])
    putStrLn "Coffee implementation 6 Expected outcome: [2, 3]"
    print (coffeeImpl6 `after` ["?coin"])


-------------------------------- Exercise 5 ------------------------------------
-- Main contributor names:          Julius Wagt
-- StudentIDs:                      (11109602)
-- Approx. completion time:         2 hours

-- Collect the output labels (starting with '!') of all transitions that leave the given states.
-- A transition from a state to itself is counted as delta (no output).
findActions :: [LabeledTransition] -> [State] -> [Label]
findActions [] _ = []
findActions ((a,b,c):xs) s
    | a `elem` s && a == c          = delta : findActions xs s
    | a `elem` s && "!" `isPrefixOf` b = b : findActions xs s
    | otherwise                     = findActions xs s

-- Instead of outputting the endstates we output the Labels from the transitions,
-- without duplicates.
out :: LTS -> [State] -> [Label]
out (states, labels, transitions, start) s = nub $ findActions transitions s

-- Check if the first LTS (implementation) is IOCO with the second (model): its outputs must
-- occur in the outputs of the model. Simplified, see the explanation printed by exercise5.
isIOCO :: LTS -> LTS -> Bool
isIOCO (s1, t1, lt1, start1) (s2, t2, lt2, start2)
    = subset (out (s1, t1, lt1, start1) (after (s1, t1, lt1, start1) t1))
             (out (s2, t2, lt2, start2) (after (s2, t2, lt2, start2) t2))

-- Compare the coffee implementations with their models.
exercise5 :: IO ()
exercise5 = do
    putStrLn "We compare whether the coffee implementations are IOCO with their model."
    putStrLn "According to Axini slides:"
    putStrLn "Coffee implementation with coffee model 1: True"
    print (isIOCO coffeeImpl1 coffeeModel1)
    putStrLn "Coffee implementation with coffee model 2: False"
    print (isIOCO coffeeImpl2 coffeeModel2)
    putStrLn "Coffee implementation with coffee model 3: True"
    print (isIOCO coffeeImpl3 coffeeModel3)
    putStrLn "Coffee implementation with coffee model 4: False"
    print (isIOCO coffeeImpl4 coffeeModel4)
    putStrLn "Coffee implementation with coffee model 5: False"
    print (isIOCO coffeeImpl5 coffeeModel5)
    putStrLn "Coffee implementation with coffee model 6: True"
    print (isIOCO coffeeImpl6 coffeeModel6)
    putStrLn "The answers are correct as far as the code is concerned, the reason coffee4 and \
        \coffee5 fail is because"
    putStrLn "I do not take into account the delta and I do not take into account the actions the \
        \model has which"
    putStrLn "the implementation does not in the case of coffeeImpl4 (implementation has no \
        \?button input)."

-- Main function which runs the exercises immediately.
main :: IO ()
main = do
    exercise1
    exercise2
    exercise3
    exercise4
    exercise5
