-- Workshop 5: binary trees and trees with any number of branches.
module Workshop5 where

-- Binary tree that only has values in the leaves.
data Blt a = Leaf a | Node (Blt a) (Blt a) deriving (Eq,Show)

exampleTree :: Blt String
exampleTree = Node (Node (Leaf "Hoare, Tony")
                         (Leaf "Turing, Alan"))
                   (Leaf "Goedel, Kurt")

-- A tree with a value and any number of branches.
data Tree a = T a [Tree a] deriving (Eq,Ord,Show)

-- Three small trees to try the functions on.
example0 = T 0 []
example1 = T 1 [T 2 [], T 3 []]
example2 = T 0 [example1,example0,example1]

-- The number of steps from the root to the deepest leaf. A single node has depth 0.
depth :: Tree a -> Int
depth (T _ []) = 0
depth (T _ ts) = foldl max 0 (map depth ts) + 1

-- Fold for trees: combines the value of a node with the results of its branches.
foldT :: (a -> [b] -> b) -> Tree a -> b
foldT f (T x ts) = f x (map (foldT f) ts)

-- Builds a tree from a start value. step gives the values of the branches.
grow :: (node -> [node]) -> node -> Tree node
grow step seed = T seed (map (grow step) (step seed))

-- The tree of coprime pairs with numbers up to n.
tree n = grow (f n) (1,1)

-- From one coprime pair to the next two. Stops when the sum is larger than n.
f n (x,y) = if x+y <= n then [(x,x+y),(x+y,y)] else []
