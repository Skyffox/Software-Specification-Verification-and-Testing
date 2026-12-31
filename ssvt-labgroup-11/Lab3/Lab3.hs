module Lab3 where

import Data.List
import Test.QuickCheck

import Lecture3
import SetOrd


-------------------------------- Exercise 1 ------------------------------------
-- Main contributor names:          Xavier van Dommelen
-- StudentIDs:                      (11321458)
-- Approx. completion time:         1.5 hours

-- Check if all possible evaluations result into false if the case it is a contradiction
contradiction :: Form -> Bool
contradiction f = not $ any (\ v -> evl v f) (allVals f)

-- Check if all possible evaluations result into True if the case it is a tautology
tautology :: Form -> Bool
tautology f = all (\ v -> evl v f) (allVals f)

-- We check if f entails g by getting all the values which results in True for
-- f afterwhich we then check if all these values also result in True for g.
entails :: Form -> Form -> Bool
entails f g = all (\ v -> evl v g) [x | x <- nub (genVals (propNames f ++ propNames g)), evl x f]

-- First we get the truth table of containing the names of f and g together;
-- We then generate every possible value for which we then check whether f and g
-- have the same result for each of these combinations. If they all have
-- the same result it is equivalent.
equiv :: Form -> Form -> Bool
equiv f g = all (\ v -> evl v f == evl v g) (nub (genVals (propNames f ++ propNames g)))

exercise1 :: IO ()
exercise1 = do
    putStrLn "-=-=-=-=-=-=-=-="
    putStrLn "Start exercise 1"
    putStrLn "-=-=-=-=-=-=-=-="
    putStrLn "First we created the 'contradiction' function."
    putStrLn "In this function we check if all results of the truth table result in False."
    putStrLn "We checked contradiction for two cases:"
    putStrLn $ "contradiction $ Cnj [Prop 1, Neg (Prop 1)] for which we expect True and we get: "
        ++ show (contradiction $ Cnj [Prop 1, Neg (Prop 1)])
    putStrLn $ "contradiction $ Dsj [Prop 1, Neg (Prop 1)] for which we expect False and we get: "
        ++ show (contradiction $ Dsj [Prop 1, Neg (Prop 1)])
    putStrLn "\n We then did the same for the function 'tautology', but instead of all possible \
        \values leading to false we checked if all possible values led to True."
    putStrLn "We checked tautology for two cases:"
    putStrLn $ "Tautology $ Dsj [Prop 1, Neg (Prop 1)] for which we expect True and we get: "
        ++ show (tautology $ Dsj [Prop 1, Neg (Prop 1)])
    putStrLn $ "Tautology $ Cnj [Prop 1, Prop 2] for which we expect False and we get: "
        ++ show (tautology $ Cnj [Prop 1, Prop 2])
    putStrLn "\n Form f entails Form g if all the values of f that lead to true also lead to true \
        \for g."
    putStrLn "For this we created the function 'entails' that generates the truth table for all \
        \possible values of f and g together. and then performs the previously described check."
    putStrLn "We checked entails for two cases:"
    putStrLn $ "entails (Prop 1) (Dsj [(Prop 1), (Prop 2)]) for which we expect True and we get: "
        ++ show (entails (Prop 1) (Dsj [Prop 1, Prop 2]))
    putStrLn $ "entails (Dsj [(Prop 1), (Prop 2)]) (Prop 1) for which we expect False and we get: "
        ++ show (entails (Dsj [Prop 1, Prop 2]) (Prop 1))
    putStrLn "For the function 'equiv' we need to check if all possible values of Form f lead to \
        \the same results of form G."
    putStrLn "We generate again all the possible value combinations of f and g together and then \
        \check in this function if all these values result into the same answer when evaluated."
    putStrLn "We checked equiv for two cases:"
    putStrLn $ "equiv (Prop 1) (Prop 1) for which we expect True and we get: "
        ++ show (equiv (Prop 1) (Prop 1))
    putStrLn $ "equiv (Prop 1) (Prop 2) for which we expect False and we get: "
        ++ show (equiv (Prop 1) (Prop 2))
    putStrLn "-=-=-=-=-=-=-=-="
    putStrLn "Done exercise 1"
    putStrLn "-=-=-=-=-=-=-=-="


-------------------------------- Exercise 2 ------------------------------------
-- Main contributor names:          Niels Zwemmer, Xavier van Dommelen
-- StudentIDs:                      (11025980), (11321458)
-- Approx. completion time:         3 hours.

exercise2 :: IO ()
exercise2 = do
    putStrLn "-=-=-=-=-=-=-=-="
    putStrLn "Start exercise 2"
    putStrLn "-=-=-=-=-=-=-=-="
    putStrLn "For this exercise, the idea is to test using the Hoare's triples method."
    putStrLn "So: {precondition}(function){postcondition}."
    putStrLn "The parser actually consists of two components that need to be tested:"
    putStrLn "The parser itself, which parses propositional formulas, and the lexer."
    putStrLn "The lexer needs to convert a String representation"
    putStrLn "of the propositional formula into tokens, which can be parsed by the"
    putStrLn "parseForm function. A few examples of testing were given by the "
    putStrLn "lecture notes, which have been extended for this exercise."
    putStrLn "For both the parser and lexer, the Hoare triples are respectively:"
    putStrLn "{valid propositional formula (String)}(x-> parse x){valid and cleaned propositional \
        \formula in String format}"
    putStrLn "{valid/invalid propositional formula (String)}(x-> lexer x){valid/invalid \
        \propositional formula (Tokenized)}"
    putStrLn "And finally, a function which converts tokenized formulas back to an easily \
        \readable format:"
    putStrLn "{valid tokenized list}(x-> parseForm x){valid propositional formula (String), []}"
    putStrLn "The empty list on the right side indicates no ambiguous characters were found."
    putStrLn "If the list still contains tokens, it means they were ambiguous. If the full output \
        \is just [],"
    putStrLn "it means the input was invalid."

    putStrLn "=================Lecture examples================="
    putStrLn "--------------------------------------------------"
    putStrLn "parse \"*(1 +(2 -3))\""
    print $ parse "*(1 + (2 - 3))"
    putStrLn "--------------------------------------------------"
    putStrLn "parse \"*(1 +(2 -3)\""
    print $ parse "*(1 +(2 -3)"
    putStrLn "--------------------------------------------------"
    putStrLn "parse \"*(1 +(2 -3))))\""
    print $ parse "*(1 +(2 -3))))"
    putStrLn "--------------------------------------------------"
    putStrLn "parseForm $ lexer \"*(1 +(2 -3))))\""
    print $ parseForm $ lexer "*(1 +(2 -3))))"
    putStrLn "--------------------------------------------------"
    putStrLn "lexer \"*(1 +(2 -3))\""
    print $ lexer "*(1 +(2 -3))"
    putStrLn "--------------------------------------------------"

    putStrLn "=========Extended tests: expected valid==========="
    putStrLn "--------------------------------------------------"
    putStrLn "lexer \"(*(1 + (2-3)) ==> *(1 + (2-3)))\""
    print $ lexer "(*(1 + (2-3)) ==> *(1 + (2-3)))"
    putStrLn "--------------------------------------------------"
    putStrLn "parseForm $ lexer \"(*(1 + (2-3)) ==> *(1 + (2-3)))\""
    print $ parseForm $ lexer "(*(1 + (2-3)) ==> *(1 + (2-3)))"
    putStrLn "--------------------------------------------------"
    putStrLn "lexer \"(*(1 + (2-3)) <=> *(1 + (2-3)))\""
    print $ lexer "(*(1 + (2-3)) <=> *(1 + (2-3)))"
    putStrLn "--------------------------------------------------"
    putStrLn "parseForm $ lexer \"(+(1 2) <=> +(3 4))\""
    print $ parseForm $ lexer "(+(1 2) <=> +(3 4))"
    putStrLn "--------------------------------------------------"

    putStrLn "========Extended tests: expected invalid=========="
    putStrLn "--------------------------------------------------"
    putStrLn "lexer \"(*(1 + (2-3)) (==>) *(1 + (2-3)))\""
    print $ lexer "(*(1 + (2-3)) (==>) *(1 + (2-3)))"
    putStrLn "--------------------------------------------------"
    putStrLn "parseForm $ lexer \"(*(1 + (2-3)) (==>) *(1 + (2-3)))\""
    print $ parseForm $ lexer "(*(1 + (2-3)) (==>) *(1 + (2-3)))"
    putStrLn "COMMENT: indeed invalid -> lexer takes invalid input, "
    putStrLn "converts it to a tokenized list, then parsing it goes wrong."
    putStrLn "In this case, the parentheses around ==> are incorrect."
    putStrLn "--------------------------------------------------"
    putStrLn "lexer \"*(1 + (2-3)) <=> *(1 + (2-3))\""
    print $ lexer "*(1 + (2-3)) <=> *(1 + (2-3))"
    putStrLn "--------------------------------------------------"
    putStrLn "parseForm $ lexer \"*(1 + (2-3)) <=> *(1 + (2-3))\""
    print $ parseForm $ lexer "*(1 + (2-3)) <=> *(1 + (2-3))"
    putStrLn "COMMENT: indeed invalid -> lexer takes invalid input, "
    putStrLn "converts it to a tokenized list, then parsing it makes"
    putStrLn "the remainder list contain all tokens of the left part."
    putStrLn "Can be fixed by using an additional set of ()."
    putStrLn "--------------------------------------------------"
    putStrLn "lexer \"((1 + 2) <=> (3 + 4))\""
    print $ lexer "((1 + 2) <=> (3 + 4))"
    putStrLn "--------------------------------------------------"
    putStrLn "parseForm $ lexer \"((1 + 2) <=> (3 + 4))\""
    print $ parseForm $ lexer "((1 + 2) <=> (3 + 4))"
    putStrLn "COMMENT: indeed invalid -> lexer takes invalid input, "
    putStrLn "converts it to a tokenized list, then parsing it goes wrong."
    putStrLn "In this case, the + operators are in infix notation instead of prefix."
    putStrLn "Prefix notation is a requirement, therefore error."
    putStrLn "--------------------------------------------------"
    putStrLn "We have thus tested that the parser and lexer work according to their"
    putStrLn "Hoare triples."
    putStrLn "-=-=-=-=-=-=-=-="
    putStrLn "Done exercise 2"
    putStrLn "-=-=-=-=-=-=-=-="


-------------------------------- Exercise 3 ------------------------------------
-- Main contributor names:          Joey Lai
-- StudentIDs:                      (11057122)
-- Approx. completion time:         4 hours

-- == Truth table function ==

-- Creates Prop forms by looking at the evaluation name and value. Because we
-- already negated the conjunction before this function, we need to flip/swap
-- the truth value of the valuation.
construct_prop :: (Name,Bool) -> Form
construct_prop (name, value)
    | not value = Prop name
    | value = Neg (Prop name)

-- Constructs all Prop forms using recursion through the valuation values.
construct_dsj_list :: Valuation -> [Form]
construct_dsj_list = map construct_prop

-- Creates a list of disjunction forms in the rows of the truth table where
-- the result is false. This is done by negating the conjunction of all the
-- values of the evaluation in that row where the result is false to get all the
-- evaluation that ends in true as output.
construct_cnj_list :: [Valuation] -> Form -> [Form]
construct_cnj_list [] _ = []
construct_cnj_list (x:xs) formula
    | not (evl x formula) = Dsj (construct_dsj_list x) : construct_cnj_list xs formula
    | otherwise = construct_cnj_list xs formula

-- == Tautology function ==

-- Constructs the positive and negative prop variables for the tautology.
construct_tautology_prop :: (Name, Bool) -> [Form]
construct_tautology_prop (name, _) = [Prop name, Neg (Prop name)]

-- Constructs all tautology Prop forms using recursion through the valuation values.
construct_tautology_dsj :: Valuation -> [Form]
construct_tautology_dsj [] = []
construct_tautology_dsj (x:xs) = construct_tautology_prop x ++ construct_tautology_dsj xs

-- Constructs all tautology disjunction using all prop variables.
create_tautology :: [Valuation] -> [Form]
create_tautology (x:_) = [Dsj (construct_tautology_dsj x)]

-- == CNF converter ==

-- Converts formulas into CNF using the truth table. This is not efficient
-- because we construct more Prop/Disjunction forms than necessary, however
-- this is simple to implement. If the list is empty, that means that the result
-- is a tautology and we will create a single disjunction list with all prop
-- variable in their positive and negation form.

-- Check if form is empty
check_not_empty_form :: [Form] -> Bool
check_not_empty_form form = form /= []

cnf :: Form -> Form
cnf formula
    | check_not_empty_form disjunctions = Cnj disjunctions
    | otherwise = Cnj (create_tautology (allVals formula))
    where disjunctions = construct_cnj_list (allVals formula) formula

exercise3 :: IO ()
exercise3 = do
    putStrLn "-=-=-=-=-=-=-=-="
    putStrLn "Start exercise 3"
    putStrLn "-=-=-=-=-=-=-=-="

    -- Small tests on different formulas to show the cnf converter
    print (Equiv (Prop 1) (Prop 2))
    -- (1<=>2)
    print (cnf(Equiv (Prop 1) (Prop 2)))
    -- *(+(-1 2) +(1 -2))
    putStrLn "\n"

    print (Cnj [Prop 1, Prop 2])
    -- *(1 2)
    print (cnf(Cnj [Prop 1, Prop 2]))
    -- *(+(-1 2) +(1 -2) +(1 2))
    putStrLn "\n"

    print (Dsj [Prop 1, Prop 2])
    -- +(1 2)
    print (cnf(Dsj [Prop 1, Prop 2]))
    -- *(+(1 2))
    putStrLn "\n"

    print (Dsj [Equiv (Prop 3) (Prop 3), Prop 1])
    -- +((3<=>3) 1)
    print (cnf(Dsj [Equiv (Prop 3) (Prop 3), Prop 1]))
    -- *(+(1 -1 3 -3))

    putStrLn "-=-=-=-=-=-=-=-="
    putStrLn "Done exercise 3"
    putStrLn "-=-=-=-=-=-=-=-="


-------------------------------- Exercise 4 ------------------------------------
-- Main contributor names:          Xavier van Dommelen, Joey Lai
-- StudentIDs:                      (11321458), (11057122)
-- Approx. completion time:         4 hours + 3 hours

-- In the implementation arbProp is 10 times more likely to occur than any other
-- statement. This was done to increase the chance that a complete formule will
-- be found and that it will not go for to long (recursion stops at the properties).
-- The property name is also limited on a range between 1 and 6, such that
-- a formula will occur more often with properties containing the same name.
-- Additionally, the generator only allows combinations of 2 elements for
-- each conjunction or disjunction at each recursion step.
instance Arbitrary Form where
    arbitrary = frequency
        [(10, arbProp), (1, arbNeg), (1, arbCnj), (1, arbDsj), (1, arbImp), (1, arbEquiv)]
        where arbProp = do
                p <- choose (1, 6)
                return $ Prop (abs p)
              arbNeg = do
                q <- arbitrary
                return (Neg q)
              arbCnj = do
                q <- arbitrary
                r <- arbitrary
                return (Cnj [q, r])
              arbDsj = do
                q <- arbitrary
                r <- arbitrary
                return (Dsj [q, r])
              arbImp = do
                q <- arbitrary
                r <- arbitrary
                return (Impl q r)
              arbEquiv = do
                q <- arbitrary
                r <- arbitrary
                return (Equiv q r)

-- Check if cnf does not contain arrows.
check_arrow_free :: Form -> Bool
check_arrow_free (Prop x) = True
check_arrow_free (Neg f) = check_arrow_free f
check_arrow_free (Cnj fs) = all check_arrow_free fs
check_arrow_free (Dsj fs) = all check_arrow_free fs
check_arrow_free (Impl f1 f2) = False
check_arrow_free (Equiv f1 f2) = False

-- Check if cnf only contains negation for atoms.
check_only_atom_negation :: Form -> Bool
check_only_atom_negation (Prop x) = True
check_only_atom_negation (Neg (Prop x)) = True

check_only_atom_negation (Cnj fs) = all check_only_atom_negation fs
check_only_atom_negation (Dsj fs) = all check_only_atom_negation fs

check_only_atom_negation (Neg (Cnj fs)) = False
check_only_atom_negation (Neg (Dsj fs)) = False
check_only_atom_negation (Neg f) = False

-- Not needed if you check on arrowfree after
check_only_atom_negation (Impl f1 f2) =
    check_only_atom_negation f1 && check_only_atom_negation f2
check_only_atom_negation (Equiv f1 f2) =
    check_only_atom_negation f1 && check_only_atom_negation f2

-- Recursively checks for each valuration if the result is the same for both
-- formulas.
check_same_truth_tables' :: [Valuation] -> Form -> Form -> Bool
check_same_truth_tables' [] _ _ = True
check_same_truth_tables' (x:xs) form1 form2
    | evl x form1 == evl x form2 = check_same_truth_tables' xs form1 form2
    | otherwise = False

-- Check if the cnf of a formula have the same truth table as before the conversion.
check_same_truth_tables :: Form -> Bool
check_same_truth_tables form
    | allVals form == allVals (cnf form) = check_same_truth_tables' (allVals form) form (cnf form)
    | otherwise = False

-- Property check if the cnf of a formula is arrowfree
prop_arrow_free :: Form -> Bool
prop_arrow_free form = check_arrow_free (cnf form)

-- Property check if the cnf of a formula only has negations in atoms
prop_only_atom_negation :: Form -> Bool
prop_only_atom_negation form = check_only_atom_negation (cnf form)

-- Property check if the cnf of a formula results in the same truth table
prop_same_truth_table :: Form -> Bool
prop_same_truth_table = check_same_truth_tables

-- Property check for all properties at the same time
prop_all :: Form -> Bool
prop_all form = prop_arrow_free form && prop_only_atom_negation form && prop_same_truth_table form

exercise4 :: IO ()
exercise4 = do
    putStrLn "-=-=-=-=-=-=-=-="
    putStrLn "Start exercise 4"
    putStrLn "-=-=-=-=-=-=-=-="
    quickCheck prop_arrow_free
    -- +++ OK, passed 100 tests.
    quickCheck prop_only_atom_negation
    -- +++ OK, passed 100 tests.
    quickCheck prop_same_truth_table
    -- +++ OK, passed 100 tests.
    quickCheck prop_all
    -- +++ OK, passed 100 tests.

    -- We can see that all properties of the postcondition hold in the
    -- random generated tests using quickcheck and our random form generator.
    --  - No arrows in the cnf
    --  - Only atoms are negated
    --  - Same truth table in cnf when compared to its normal form
    --  - All properties also holds when they are checked together
    -- Therefore, we can conclude that the cnf converter is correct on these
    -- postcondition properties.
    putStrLn "-=-=-=-=-=-=-=-="
    putStrLn "Done exercise 4"
    putStrLn "-=-=-=-=-=-=-=-="


-------------------------------- Exercise 5 ------------------------------------
-- Main contributor names:          Niels Zwemmer, Xavier van Dommelen, Julius Wagt
-- StudentIDs:                      (11025980), (11321458), (11109602)
-- Approx. completion time:         3 hours.

-- Function which returns the set of all subformulas of a formula, including itself.
sub :: Form -> Set Form
sub (Prop x) = Set [Prop x]
sub (Neg f) = unionSet (Set [Neg f]) (sub f)
sub f@(Cnj fs) = foldr (unionSet . sub) (Set [f]) fs
sub f@(Dsj fs) = foldr (unionSet . sub) (Set [f]) fs
sub f@(Impl f1 f2) = unionSet ( unionSet (Set [f]) (sub f1)) (sub f2)
sub f@(Equiv f1 f2) = unionSet ( unionSet (Set [f]) (sub f1)) (sub f2)

-- Function which calculates exactly how many subformulas are
-- calculated when going over the Form recursively. Does not account for
-- duplicates.
nsub :: Form -> Int
nsub (Prop x) = 1
nsub (Neg f) = 1 + nsub f
nsub (Cnj fs) = 1 + sum (map nsub fs)
nsub (Dsj fs) = 1 + sum (map nsub fs)
nsub (Impl f1 f2) = 1 + nsub f1 + nsub f2
nsub (Equiv f1 f2) = 1 + nsub f1 + nsub f2

-- Function which uses lists instead of sets, which allows for duplicates
-- as per the specification of the assignment. These duplicates can later be
-- filtered out by using the function list2set.
listsub :: Form -> [Form]
listsub (Prop x) = [Prop x]
listsub (Neg f) = Neg f : listsub f
listsub f@(Cnj fs) = f : concatMap listsub fs
listsub f@(Dsj fs) = f : concatMap listsub fs
listsub f@(Impl f1 f2) = [f] ++ listsub f1 ++ listsub f2
listsub f@(Equiv f1 f2) = [f] ++ listsub f1 ++ listsub f2

-- Property check if the form exists as a subset of the final set of subformulas.
prop_same_root :: Form -> Bool
prop_same_root form = inSet form (sub form)

-- Property check if the length of our list version of the calculation
-- of subformulas is equal to that of the alternative, recursive calculation
-- of the exact total amount of subformulas.
prop_same_length_nsub :: Form -> Bool
prop_same_length_nsub form = length (listsub form) == nsub form

-- Property check if for all subformulas, their property names are also
-- propertynames in the original formula.
-- This way, no property names can be in the subformula which
-- are not in the original formula.
prop_same_names :: Form -> Bool
prop_same_names form = all (\ f -> subSet (names f) (names form)) (listsub form)
    where names = list2set . propNames

-- Property check if the list (converted to a set to remove duplicates) is equal
-- to the subformula calculation function result. (sub form).
prop_same_elements :: Form -> Bool
prop_same_elements form = list2set (listsub form) == sub form

-- Main entry point of the exercise5.
exercise5 :: IO ()
exercise5 = do
    putStrLn "-=-=-=-=-=-=-=-="
    putStrLn "Start exercise 5"
    putStrLn "-=-=-=-=-=-=-=-="
    putStrLn "-------------------------------------------------------------"
    putStrLn "Check property if the original form exists as a subset of"
    putStrLn "final subset."
    quickCheck prop_same_root
    putStrLn "-------------------------------------------------------------"
    putStrLn "Check property if length of list version of subformulas is"
    putStrLn "equal to our alternative recursive function which "
    putStrLn "keeps track of a counter."
    quickCheck prop_same_length_nsub
    putStrLn "-------------------------------------------------------------"
    putStrLn "Check property if all property names for each subformula are"
    putStrLn "also present in the original formula."
    quickCheck prop_same_names
    putStrLn "-------------------------------------------------------------"
    putStrLn "Finally, check if the converted set from our list version of"
    putStrLn "subformulas is equal to the original sub function calculation"
    quickCheck prop_same_elements
    putStrLn "-------------------------------------------------------------"

    putStrLn "-=-=-=-=-=-=-=-="
    putStrLn "Done exercise 5"
    putStrLn "-=-=-=-=-=-=-=-="


-------------------------------- Exercise 6 ------------------------------------
-- Main contributor names:          Joey Lai , Julius Wagt
-- StudentIDs:                      (11057122), (11109602)
-- Approx. completion time:         5 hours

type Clause  = [Int]
type Clauses = [Clause]

-- Converts a prop to an int by looking at the prop name and if it's in negation
-- form.
convert_prop :: Form -> Int
convert_prop (Prop name) = name
convert_prop (Neg (Prop name)) = -name

-- Recursively loops through the disjunction to create integers of each prop.
convert_prop_list :: [Form] -> Clause
convert_prop_list = map convert_prop

-- Converts the disjunction to a clause consisting of ints.
create_clausule :: Form -> Clause
create_clausule (Dsj x) = convert_prop_list x

-- Converts a cnf formula to clauses by creating separate clause lists of the
-- conjunction.
cnf2cls :: Form -> Clauses
cnf2cls (Cnj x) = map create_clausule x

-- Results true if it matches with the prop value and its valuation. Returns
-- false otherwise.
evl_clause :: Valuation -> Int -> Bool
evl_clause ((i,b):xs) prop_int
    | (prop_int == i)  && b = True
    | (prop_int == -i) && not b = True
    | (prop_int == i)  && not b = False
    | (prop_int == -i) && b = False
    | otherwise = evl_clause xs prop_int

-- Evaluates the clause as true if any of the clause in the disjunction result in true
evl_cls_dsj :: Valuation -> Clause -> Bool
evl_cls_dsj val = any (evl_clause val)

-- Evaluates the clauses as true if all clause in the conjunction result in true
evl_cls_cnj :: Valuation -> Clauses -> Bool
evl_cls_cnj val = all (evl_cls_dsj val)

-- Recursively checks if a clause contains no 0
check_no_zero_cl :: Clause -> Bool
check_no_zero_cl [] = True
check_no_zero_cl (x:xs)
    | x /= 0 = check_no_zero_cl xs
    | otherwise = False

-- Recursively checks every clause in clauses if it contains no 0.
check_no_zero_cls :: Clauses -> Bool
check_no_zero_cls [] = True
check_no_zero_cls (x:xs)
    | check_no_zero_cl x = check_no_zero_cls xs
    | otherwise = False

-- Recursively checks for each valuration if the result is the same for the formula
-- and its clauses form.
check_cls_same_truth_table :: [Valuation] -> Form -> Clauses -> Bool
check_cls_same_truth_table [] _ _ = True
check_cls_same_truth_table (x:xs) form cls
    | evl x form == evl_cls_cnj x cls = check_cls_same_truth_table xs form cls
    | otherwise = False

-- Property check if the clauses of a form contain no 0s
prop_no_zero :: Form -> Bool
prop_no_zero form = check_no_zero_cls (cnf2cls (cnf form))

-- Property check if the clauses has the same truth table form as its formula
-- before the conversion.
prop_cls_same_truth_table :: Form -> Bool
prop_cls_same_truth_table form = check_cls_same_truth_table (allVals form) form (cnf2cls (cnf form))

-- Property check for all properties at the same time
prop_cls_all :: Form -> Bool
prop_cls_all form = prop_no_zero form && prop_cls_same_truth_table form

exercise6 :: IO ()
exercise6 = do
    putStrLn "-=-=-=-=-=-=-=-="
    putStrLn "Start exercise 6"
    putStrLn "-=-=-=-=-=-=-=-="
    quickCheck prop_no_zero
    -- +++ OK, passed 100 tests.
    quickCheck prop_cls_same_truth_table
    -- +++ OK, passed 100 tests.
    quickCheck prop_cls_all
    -- +++ OK, passed 100 tests.

    -- We can see that all properties of the postcondition hold in the
    -- random generated tests using quickcheck and our random form generator.
    --  - No 0s in the clauses
    --  - Same truth table in clauses form when compared to its normal form
    --  - All properties also holds when they are checked together
    -- Therefore, we can conclude that the cnf converter is correct on these
    -- postcondition properties.
    putStrLn "-=-=-=-=-=-=-=-="
    putStrLn "Done exercise 6"
    putStrLn "-=-=-=-=-=-=-=-="


-------------------------------- Bonus -----------------------------------------
-- Main contributor names:          Julius Wagt
-- StudentIDs:                      (11109602)
-- Approx. completion time:         4 hours

-- Generate Fibonacci numbers.
fibs' = 0 : 1 : zipWith (+) fibs' (tail fibs')

-- By considering the terms in the Fibonacci sequence whose values do not exceed
-- argument limit, find the sum of the even-valued terms.
bonus2 :: Integer -> Integer
bonus2 limit = sum [x | x <- takeWhile(<=limit) fibs', even x]

-- What is the index of the first term in the Fibonacci sequence to contain 1000 digits?
-- The smallest number with 1000 digits is 10^999, so call this with 999. The list starts at
-- index 0, so the number of terms below that limit is the index of the first larger term.
bonus25 :: Integer -> Int
bonus25 limit = length (takeWhile (< (10 ^ limit)) fibs')

-- Generate prime numbers and filter all even numbers since those would never be prime. I would
-- have rather done this with a sieve.
findPrimes :: [Integer]
findPrimes = lst (2 : [3, 5..1000000])
    where lst (h:t) = h : lst [x | x <- t, x `mod` h /= 0]

-- The logic behind this one is great. We are to find the value of n < 1000000 for which
-- n / phi(n) is a maximum. Where phi(n) is Eulers Totient function, this function is used
-- to determine the number of numbers less than n which are relatively prime to n.
-- Relatively prime means they share no common positive divisors except 1. So for example
-- phi(9) has: 1, 2, 4, 5, 7 and 8 as relatively prime meaning phi(9) = 6. So in order to
-- maximize this equation we want to find the least amount of numbers that are relatively
-- prime to n. A great solution to this would be to take a number with the most distinct
-- prime factors. Our answer is then the product of primes untill we reach a number that
-- is larger than 1000000. I do not know enough Haskell to code this nicely, so instead
-- I take the first seven prime numbers, since the product of these is smaller than 1000000,
-- and results in the maximum value for n/phi(n).
bonus69 :: Integer
bonus69 = product (take 7 findPrimes)

-- Run all the bonus Euler problems.
bonus :: IO ()
bonus = do
    putStrLn "-=-=-=-=-=-=-=-="
    putStrLn "Start bonus"
    putStrLn "-=-=-=-=-=-=-=-="
    -- Euler problem 2: Execution time = 0.02 SEC // Answer: 4613732
    putStrLn "== Euler Problem 2 | Expected answer: 4613732 =="
    print (bonus2 4000000)

    -- Euler problem 25: Execution time = 0.02 SEC // Answer: 4782
    putStrLn "== Euler Problem 25 | Expected answer: 4782 =="
    print (bonus25 999)

    -- Euler problem 69: Execution time = 0.01 SEC // Answer: 510510
    putStrLn "== Euler Problem 69 | Expected answer: 510510 =="
    print bonus69

    putStrLn ""
    putStrLn "Test Problem 2"
    putStrLn "If we consider the limit to be 50, then all the even Fibonacci numbers will be:"
    putStrLn "2, 8 and 34. So the expected output will be 44."
    print (bonus2 50)
    putStrLn "As for the correctness, the function fibs' generates Fibonacci numbers"
    putStrLn "according to the formula Fn = Fn-1 + Fn-2 where F0 = 0 and F1 = 1."

    putStrLn ""
    putStrLn "Test Problem 25"
    putStrLn "It might be easier to consider the first Fibonacci number with 2 or 3 digits."
    putStrLn "We know that 10^(n-1) = number with n digits, in the case with 3 the first number"
    putStrLn "to have 3 digits is 100. Therefore 10^2 would be that number. The expected answers"
    putStrLn "here would be 13 and 144, the index of which are 7 and 12. The Fibonacci sequence"
    putStrLn "up to that point is: 1 -> 1 -> 2 -> 3 -> 5 -> 8 -> 13 -> 21 -> 34 -> 55 -> 89 -> 144"
    print (bonus25 1)
    print (bonus25 2)

    putStrLn "Test Problem 69"
    putStrLn "Generating all divisors is too much work so instead of a small example I will try and"
    putStrLn "prove the formula. We are trying to maximize the following function: n / n PRODp|n \
        \(1 - 1/p)"
    putStrLn "this translates to: 1 / PRODp|n (1 - 1/p). So now we know by minimizing the \
        \denominator we"
    putStrLn "maximize the function. By taking the smallest distinct prime numbers we ensure \
        \smallest denominator."
    putStrLn "This is because multiples of these primes can not be relatively primes anymore."
    putStrLn "If we consider 2*3*5 = 30 this would maximize the function for n < 210. This is \
        \because"
    putStrLn "phi(30) = 8 = (1,7,11,13,17,19,23,29) we see all the duplicates from 2, 3 and 5 \
        \have vanished"
    putStrLn "from the list of relative primes."

    putStrLn "-=-=-=-=-=-=-=-="
    putStrLn "Done bonus"
    putStrLn "-=-=-=-=-=-=-=-="

-- Mainfunction which runs the exercises immediately.
main :: IO ()
main = do
    exercise1
    exercise2
    exercise3
    exercise4
    exercise5
    exercise6
    bonus
