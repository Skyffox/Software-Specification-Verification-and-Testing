-- Lecture 3: small programs in a functional style, and propositional logic (formulas, truth
-- tables, a parser and normal forms).
module Lecture3

where 

import Data.List
import Data.Char
import Test.QuickCheck

-- Implication: "if p then q". Only False when p is True and q is False.
infix 1 --> 
(-->) :: Bool -> Bool -> Bool
p --> q = (not p) || q

-- Function composition from left to right: first f, then g.
infixl 2 #

(#) :: (a -> b) -> (b -> c) -> (a -> c)
(#) = flip (.)

-- Application with the value first: x $$ f is the same as f x.
infixl 1 $$

($$) :: a -> (a -> b) -> b
($$) = flip ($)

-- Changes a function in one point: for x it now returns y.
update :: Eq a => (a -> b) -> (a,b) -> a -> b
update f (x,y) = \ z -> if x == z then y else f z 

-- Applies a list of such changes, from left to right.
updates :: Eq a => (a -> b) -> [(a,b)] -> a -> b
updates = foldl update 

-- The memory of a program: the environment gives the value of every variable.
type Var = String
type Env = Var -> Integer

-- Expressions: a number, a variable, or a sum, difference or product.
data Expr = I Integer
          | V Var 
          | Add Expr Expr 
          | Subtr Expr Expr 
          | Mult Expr Expr 
          deriving (Eq,Show)

-- Calculates the value of an expression in an environment.
eval :: Expr -> Env -> Integer 
eval (I i) _ = i 
eval (V name) env = env name
eval (Add e1 e2) env = (eval e1 env) + (eval e2 env)
eval (Subtr e1 e2) env = (eval e1 env) - (eval e2 env)
eval (Mult e1 e2) env = (eval e1 env) * (eval e2 env)

-- Assignment: gives the variable the value of the expression.
assign :: Var -> Expr -> Env -> Env 
assign var expr env =  update env (var, eval expr env)

-- An empty memory: every variable is undefined.
initEnv :: Env 
initEnv = \ _ -> undefined

initE :: Env
initE = const undefined

-- Runs x := 3; y := 5; x := x * y and returns x, which is 15.
example = initEnv $$ 
          assign "x" (I 3) # 
          assign "y" (I 5) # 
          assign "x" (Mult (V "x") (V "y")) #
          eval (V "x")

-- While loop: repeats f as long as p holds.
while :: (a -> Bool) -> (a -> a) -> a -> a
while = until . (not.)

-- Greatest common divisor, by subtracting the smallest from the largest number
-- until both are equal. Only for positive numbers.
euclid m n = (m,n) $$
   while (\ (x,y) -> x /= y) 
         (\ (x,y) -> if x > y then (x-y,y) 
                              else (x,y-x)) #
         fst

-- The same, written with until.
euclid' m n = fst $ eucl (m,n) where
     eucl = until (uncurry  (==))
         (\ (x,y) -> if x > y then (x-y,y) else (x,y-x))

-- While loop followed by a last step r that picks the result.
whiler :: (a -> Bool) -> (a -> a) -> (a -> b) -> a -> b
whiler p f r = while p f # r

-- The same as euclid, written with whiler.
euclid2 m n = (m,n) $$
          whiler (\ (x,y) -> x /= y) 
                 (\ (x,y) -> if x > y then (x-y,y) 
                                      else (x,y-x))
                 fst


-- The n-th Fibonacci number, written as a while loop.
fibonacci :: Integer -> Integer
fibonacci n = (0,1,n) $$ whiler 
           (\ (_,_,n) -> n > 0)
           (\ (x,y,n) -> (y,x+y,n-1))
           (\ (x,_,_) -> x)

-- The same loop, written with recursion. x and y are two neighbouring Fibonacci numbers.
fb' :: Integer -> Integer -> Integer -> Integer
fb' x y 0 = x
fb' x y n = fb' y (x+y) (n-1)

-- The n-th Fibonacci number, using fb'.
fb :: Integer -> Integer
fb n = fb' 0 1 n 

-- All Fibonacci numbers (infinite).
fibs = 0 : 1 : zipWith (+) fibs (tail fibs)

-- The name of a proposition, which is a number here.
type Name = Int

-- Formulas: a proposition, not, and, or, implication and equivalence.
data Form = Prop Name
          | Neg  Form
          | Cnj [Form]
          | Dsj [Form]
          | Impl Form Form 
          | Equiv Form Form 
          deriving (Eq,Ord)

-- Shows a formula in prefix notation: *(1 2) is "1 and 2", +(1 2) is "1 or 2", -1 is "not 1".
instance Show Form where 
  show (Prop x)   = show x
  show (Neg f)    = '-' : show f 
  show (Cnj fs)     = "*(" ++ showLst fs ++ ")"
  show (Dsj fs)     = "+(" ++ showLst fs ++ ")"
  show (Impl f1 f2)  = "(" ++ show f1 ++ "==>" 
                           ++ show f2 ++ ")"
  show (Equiv f1 f2)  = "(" ++ show f1 ++ "<=>" 
                           ++ show f2 ++ ")"

-- Shows a list of formulas with spaces in between.
showLst,showRest :: [Form] -> String
showLst [] = ""
showLst (f:fs) = show f ++ showRest fs
showRest [] = ""
showRest (f:fs) = ' ': show f ++ showRest fs

-- Three propositions and three formulas to try things out.
p = Prop 1
q = Prop 2
r = Prop 3 

form1 = Equiv (Impl p q) (Impl (Neg q) (Neg p))
form2 = Equiv (Impl p q) (Impl (Neg p) (Neg q))
form3 = Impl (Cnj [Impl p q, Impl q r]) (Impl p r)

-- All proposition names in a formula, sorted and without duplicates.
propNames :: Form -> [Name]
propNames = sort.nub.pnames where 
  pnames (Prop name) = [name]
  pnames (Neg f)  = pnames f
  pnames (Cnj fs) = concatMap pnames fs
  pnames (Dsj fs) = concatMap pnames fs
  pnames (Impl f1 f2)  = concatMap pnames [f1,f2]
  pnames (Equiv f1 f2) = concatMap pnames [f1,f2]

-- A valuation says for every proposition whether it is true. It is one row of a truth table.
type Valuation = [(Name,Bool)]

-- | all possible valuations for lists of prop letters
genVals :: [Name] -> [Valuation]
genVals [] = [[]]
genVals (name:names) = 
  map ((name,True) :) (genVals names)
  ++ map ((name,False):) (genVals names)

-- | generate all possible valuations for a formula
allVals :: Form -> [Valuation]
allVals = genVals . propNames

-- A valuation can also be a function. The next two functions convert between both forms.
type ValFct = Name -> Bool

val2fct :: Valuation -> ValFct
val2fct = updates (\ _ -> undefined)

fct2val :: [Name] -> ValFct -> Valuation
fct2val domain f = map (\x -> (x,f x)) domain 

-- Calculates whether a formula is true for a valuation.
evl :: Valuation -> Form -> Bool
evl [] (Prop c)    = error ("no info: " ++ show c)
evl ((i,b):xs) (Prop c)
     | c == i    = b
     | otherwise = evl xs (Prop c)
evl xs (Neg f)  = not (evl xs f)
evl xs (Cnj fs) = all (evl xs) fs
evl xs (Dsj fs) = any (evl xs) fs
evl xs (Impl f1 f2) = evl xs f1 --> evl xs f2
evl xs (Equiv f1 f2) = evl xs f1 == evl xs f2

-- Is there a valuation for which the formula is true?
satisfiable :: Form -> Bool
satisfiable f = any (\ v -> evl v f) (allVals f)

-- The symbols that a formula consists of. OP and CP are the opening and closing parenthesis.
data Token 
      = TokenNeg
      | TokenCnj
      | TokenDsj
      | TokenImpl
      | TokenEquiv 
      | TokenInt Int 
      | TokenOP
      | TokenCP
 deriving (Show,Eq)

-- Splits a text into tokens. Stops with an error on an unknown symbol.
lexer :: String -> [Token]
lexer [] = []
lexer (c:cs) | isSpace c = lexer cs
             | isDigit c = lexNum (c:cs) 
lexer ('(':cs) = TokenOP : lexer cs
lexer (')':cs) = TokenCP : lexer cs
lexer ('*':cs) = TokenCnj : lexer cs
lexer ('+':cs) = TokenDsj : lexer cs
lexer ('-':cs) = TokenNeg : lexer cs 
lexer ('=':'=':'>':cs) = TokenImpl : lexer cs
lexer ('<':'=':'>':cs) = TokenEquiv : lexer cs
lexer (x:_) = error ("unknown token: " ++ [x])

-- Reads a whole number, which can have more than one digit.
lexNum cs = TokenInt (read num) : lexer rest
     where (num,rest) = span isDigit cs

-- A parser reads the start of a list and returns the result together with the rest of the list.
-- An empty list means that parsing failed.
type Parser a b = [a] -> [(b,[a])]

-- A parser that always succeeds and reads nothing.
succeed :: b -> Parser a b
succeed x xs = [(x,xs)]

-- Reads one formula. Implication and equivalence need parentheses around them.
parseForm :: Parser Token Form 
parseForm (TokenInt x: tokens) = [(Prop x,tokens)]
parseForm (TokenNeg : tokens) =
  [ (Neg f, rest) | (f,rest) <- parseForm tokens ]
parseForm (TokenCnj : TokenOP : tokens) = 
  [ (Cnj fs, rest) | (fs,rest) <- parseForms tokens ]
parseForm (TokenDsj : TokenOP : tokens) = 
  [ (Dsj fs, rest) | (fs,rest) <- parseForms tokens ]
parseForm (TokenOP : tokens) = 
  [ (Impl f1 f2, rest) | (f1,ys) <- parseForm tokens,
                         (f2,rest) <- parseImpl ys ]
   ++
  [ (Equiv f1 f2, rest) | (f1,ys) <- parseForm tokens,
                          (f2,rest) <- parseEquiv ys ] 
parseForm tokens = []

-- Reads formulas up to the closing parenthesis.
parseForms :: Parser Token [Form] 
parseForms (TokenCP : tokens) = succeed [] tokens
parseForms tokens = 
   [(f:fs, rest) | (f,ys) <- parseForm tokens, 
                   (fs,rest) <- parseForms ys ]

-- Reads the part after the first formula of an implication: ==> formula ).
parseImpl :: Parser Token Form
parseImpl (TokenImpl : tokens) = 
  [ (f,ys) | (f,y:ys) <- parseForm tokens, y == TokenCP ]
parseImpl tokens = []

-- The same for an equivalence: <=> formula ).
parseEquiv :: Parser Token Form
parseEquiv (TokenEquiv : tokens) = 
  [ (f,ys) | (f,y:ys) <- parseForm tokens, y == TokenCP ]
parseEquiv tokens = []

-- Turns a text into a formula. The result is [] if the text is not a valid formula.
-- Anything left after the first formula is ignored.
parse :: String -> [Form]
parse s = [ f | (f,_) <- parseForm (lexer s) ]

-- Rewrites a formula without implications and equivalences.
arrowfree :: Form -> Form 
arrowfree (Prop x) = Prop x 
arrowfree (Neg f) = Neg (arrowfree f)
arrowfree (Cnj fs) = Cnj (map arrowfree fs)
arrowfree (Dsj fs) = Dsj (map arrowfree fs)
arrowfree (Impl f1 f2) = 
  Dsj [Neg (arrowfree f1), arrowfree f2]
arrowfree (Equiv f1 f2) = 
  Dsj [Cnj [f1', f2'], Cnj [Neg f1', Neg f2']]
  where f1' = arrowfree f1
        f2' = arrowfree f2

-- Negation normal form: moves every "not" inwards, until it is directly before a proposition.
-- The formula must be arrowfree already, otherwise there is no matching case.
nnf :: Form -> Form 
nnf (Prop x) = Prop x
nnf (Neg (Prop x)) = Neg (Prop x)
nnf (Neg (Neg f)) = nnf f
nnf (Cnj fs) = Cnj (map nnf fs)
nnf (Dsj fs) = Dsj (map nnf fs)
nnf (Neg (Cnj fs)) = Dsj (map (nnf.Neg) fs)
nnf (Neg (Dsj fs)) = Cnj (map (nnf.Neg) fs)
