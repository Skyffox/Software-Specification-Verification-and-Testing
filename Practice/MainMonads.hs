-- Practice with monads: different ways to work with a random number in IO.
module Main where

import Debug.Trace

import Lecture2

-- The functions below write "get a random number and add 10" in different ways:
-- with do-notation, >>=, =<< and <$>. The versions with a different result have a comment.
randomPlusTen :: Int -> IO Int
randomPlusTen x = do
    a <- getRandomInt x
    return $ a + 10

-- With >>= and a function that has a name for the result.
randomPlusTen' :: Int -> IO Int
randomPlusTen' x = getRandomInt x >>= \a -> return $ a + 10

-- With >>= and without a name for the result.
randomPlusTen'' :: Int -> IO Int
randomPlusTen'' x = getRandomInt x >>= return . (+10)

-- With <$>, which applies a function to the result. This is the shortest way.
randomPlusTen''' :: Int -> IO Int
randomPlusTen''' x = (+10) <$> getRandomInt x

-- This one is different. It multiplies by 3, and trace prints a message when it runs.
randomPlusTen'''' :: Int -> IO Int
randomPlusTen'''' x = trace "print" (fmap (*3) (getRandomInt x))

-- The same as randomPlusTen'''.
randomPlusTen''''' :: Int -> IO Int
randomPlusTen''''' x = (+10) <$> getRandomInt x

-- This one is different. It first applies +10 to the input variable and then passes it to
-- getRandomInt.
randomPlusTen'''''' :: Int -> IO Int
randomPlusTen'''''' = getRandomInt <$> (+10)

main :: IO ()
main = do
    randomPlusTen 100 >>= \x -> putStrLn ("Random 0-100 plus 10: " ++ show x)
    randomPlusTen' 100 >>= \x -> putStrLn ("Random 0-100 plus 10: " ++ show x)
    randomPlusTen'' 100 >>= \x -> putStrLn ("Random 0-100 plus 10: " ++ show x)
    randomPlusTen''' 100 >>= \x -> putStrLn ("Random 0-100 plus 10: " ++ show x)
    randomPlusTen'''' 100 >>= \x -> putStrLn ("Random 0-100 plus 10: " ++ show x)
    randomPlusTen''''' 100 >>= \x -> putStrLn ("Random 0-100 plus 10: " ++ show x)
    randomPlusTen'''''' 100 >>= \x -> putStrLn ("Random 0-100 plus 10: " ++ show x)
    putStrLn "Done :)"
