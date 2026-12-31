-- Lecture 4: a small programming language with an interpreter, fixpoints, and an invariant
-- test for the pebble game.
-- Handed out by the course. The comments were added later.
module Lecture4

where 

import Data.List
import Data.Char
import Test.QuickCheck

-- Changes a function in one point: for x it now returns y.
update :: Eq a => (a -> b) -> (a,b) -> a -> b
update f (x,y) = \ z -> if x == z then y else f z 

-- Applies a list of such changes, from left to right.
updates :: Eq a => (a -> b) -> [(a,b)] -> a -> b
updates = foldl update

-- Application with the value first: x $$ f is the same as f x.
infixl 1 $$

($$) :: a -> (a -> b) -> b
($$) = flip ($)

-- The memory of a program: the environment gives the value of every variable.
type Var = String
type Env = Var -> Integer

-- Expressions: a number, a variable, or a sum, difference or product.
data Expr = I Integer | V Var 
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

-- Conditions: a variable, equal, less than, greater than, not, and, or.
data Condition = Prp Var 
               | Eq Expr Expr 
               | Lt Expr Expr 
               | Gt Expr Expr 
               | Ng Condition 
               | Cj [Condition] 
               | Dj [Condition]
               deriving (Eq,Show)

-- Statements: assignment, if-then-else, a list of statements, and a while loop.
data Statement = Ass Var Expr
               | Cond Condition Statement Statement
               | Seq [Statement]
               | While Condition Statement
               deriving (Eq,Show)

-- Calculates whether a condition is true.
-- NOTE: there is no case for Prp, so a program that uses it (such as fib') crashes.
evalc :: Condition -> Env -> Bool
evalc (Eq e1 e2) env = eval e1 env == eval e2 env
evalc (Lt e1 e2) env = eval e1 env <  eval e2 env
evalc (Gt e1 e2) env = eval e1 env >  eval e2 env 
evalc (Ng c) env = not (evalc c env)
evalc (Cj cs) env = and (map (\ c -> evalc c env) cs)
evalc (Dj cs) env = or  (map (\ c -> evalc c env) cs)

-- Runs a statement and returns the changed memory.
exec :: Statement -> Env -> Env 
exec (Ass v e) env = assign v e env
exec (Cond c s1 s2) env = 
 if evalc c env then exec s1 env else exec s2 env 
exec (Seq ss) env = foldl (flip exec) env ss 
exec w@(While c s) env = 
 if not (evalc c env) then env 
 else exec w (exec s env) 

-- A program that calculates the n-th Fibonacci number in x. The input is n.
fib :: Statement
fib = Seq [Ass "x" (I 0), Ass "y" (I 1), 
           While (Gt (V "n") (I 0))
             (Seq [Ass "z" (V "x"), 
                   Ass "x" (V "y"),
                   Ass "y" (Add (V "z") (V "y")), 
                   Ass "n" (Subtr (V "n") (I 1))])]

-- The same program with the condition Prp "n". It does not run, see the note at evalc.
fib' :: Statement
fib' = Seq [Ass "x" (I 0), Ass "y" (I 1),
           While (Prp "n")
             (Seq [Ass "z" (V "x"),
                   Ass "x" (V "y"),
                   Ass "y" (Add (V "z") (V "y")),
                   Ass "n" (Subtr (V "n") (I 1))])]

-- Runs a program with the given start values and returns the values of the variables in vars.
run :: [(Var,Integer)] -> Statement -> [Var] -> [Integer]
run xs program vars = 
  exec program (updates initEnv xs) $$ 
    \ env -> map (\c -> eval c env) (map V vars)

-- Runs fib. The result is a list with one number.
runFib n = run [("n",n)] fib ["x"]

-- While loop: repeats f as long as p holds.
while :: (a -> Bool) -> (a -> a) -> a -> a
while = until . (not.)

-- While loop followed by a last step r that picks the result.
whiler :: (a -> Bool) -> (a -> a) -> (a -> b) -> a -> b
whiler p f r = r . while p f 

-- The n-th Fibonacci number, written as a while loop.
fibonacci :: Integer -> Integer
fibonacci n = fibon (0,1,n) where 
  fibon = whiler 
           (\ (_,_,n) -> n > 0)
           (\ (x,y,n) -> (y,x+y,n-1))
           (\ (x,_,_) -> x)

-- Repeats f until the value no longer changes: x is then a fixpoint of f.
fp :: Eq a => (a -> a) -> a -> a 
fp f = until (\ x -> x == f x) f

-- Fibonacci with fp. Returns all three values; the answer is the first one.
fbo n = (0,1,n) $$ 
         fp (\ (x,y,k) -> if k == 0 then (x,y,k) else (y,x+y,k-1))

-- One step of the Babylonian method to get closer to the square root of a.
bab a = \ x -> ((x + a/x)/2)

-- The square root of a: repeats the step until the value no longer changes.
sr a = fp (bab a) a

-- Like fp, but returns all values on the way to the fixpoint.
iterateFix :: Eq a => (a -> a) -> a -> [a]
iterateFix f = apprx . iterate f where
  apprx (x:y:zs) = if x == y then [x] else x: apprx (y:zs)

-- The fixpoint of a function on functions. This gives recursion without a function that
-- calls itself by name.
fix :: (a -> a) -> a
fix f = f (fix f)

-- Fibonacci in three ways: with fix, with a tuple, and with separate arguments.
fbx n = (0,1,n) $$ 
         fix (\ f (x,y,k) -> if k == 0 then x else f (y,x+y,k-1))

fbb n = fbbb (0,1,n) where 
  fbbb (x,y,n) = if n == 0 then x else fbbb (y,x+y,n-1)

fbc n = fbbc 0 1 n where 
  fbbc x y n = if n == 0 then x else fbbc y (x+y) (n-1)

-- The functions fp, until and while again, now written with fix.
fp' :: Eq a => (a -> a) -> a -> a
fp' f = fix (\ g x -> if x == f x then x else g (f x))

until' :: (a -> Bool) -> (a -> a) -> a -> a
until' p f = fix 
              (\ g x -> if p x then x else g (f x))

while' :: (a -> Bool) -> (a -> a) -> a -> a
while' p f = fix 
              (\ g x -> if not (p x) then x else g (f x))

-- Pebble game: a row of white (W) and black (B) pebbles.
data Color = W | B deriving (Eq,Show)

-- Repeatedly replaces the first two pebbles by one, until one pebble is left.
-- Two of the same colour become black, two different colours become white.
drawPebble :: [Color] -> [Color]
drawPebble [] = []
drawPebble [x] = [x]
drawPebble (W:W:xs) = drawPebble (B:xs) 
drawPebble (B:B:xs) = drawPebble (B:xs) 
drawPebble (W:B:xs) = drawPebble (W:xs) 
drawPebble (B:W:xs) = drawPebble (W:xs) 

-- The result together with the row it came from.
drawPebbleList xs = (drawPebble xs, xs)

-- The same, with the parity of the white pebbles in front.
parityDrawPebbleList xs = (parityW (drawPebble xs), drawPebble xs, xs)

-- Random pebbles for QuickCheck.
instance Arbitrary Color where
  arbitrary = oneof [return W, return B]

-- The number of white pebbles.
numberW :: [Color] -> Int
numberW = length . (filter (== W)) 
    
-- Is the number of white pebbles even (0) or odd (1)?
parityW :: [Color] -> Int
parityW xs =  mod (numberW xs) 2
    
-- The parity of the white pebbles does not change during the game. This test passes.
prop_invariant xs = 
  parityW xs == parityW (drawPebble xs)

-- The number of pebbles stays the same. This test fails, because pebbles are taken away.
prop_length xs = length xs == length (drawPebble xs)

-- Prints the result of f for some random values from generator g.
sampleF f g =
 do cases <- sample' g
    sequence_ (map (print.f) cases)
