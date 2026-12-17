module Main where

import Data.IORef
import System.IO (getLine)
import Text.Read (read)

makeRefWith :: Int -> IO (IORef Int)
makeRefWith x = do
    ref <- newIORef 0
    writeIORef ref x
    pure ref

main :: IO ()
main = do
    x <- read <$> getLine
    ref <- makeRefWith x
    readIORef ref >>= print
