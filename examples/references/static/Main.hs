module Main where

import Data.IORef

makeRef :: IO (IORef Int)
makeRef = do
    ref <- newIORef 0
    writeIORef ref 42
    pure ref

main :: IO ()
main = do
    ref <- makeRef
    readIORef ref >>= print
