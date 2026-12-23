module Main where

dyn :: a -> a
dyn = _primitive "nounroll"

observe :: a -> a
observe = _primitive "observe"

lists :: Int -> [Int]
lists x = x : x : x : dyn lists (x + 1)

printList :: [Int] -> IO ()
printList []     = return ()
printList (x:xs) = print x >> printList xs

g :: Int -> IO ()
g x = printList (observe lists x)

main :: IO ()
main = g 0
