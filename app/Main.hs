module Main (main) where

import MicroPE.Options
import MicroPE.Env

main :: IO ()
main = do
    opts <- parseOptions
    print opts
    print $ initialHeap opts