module Main (main) where

import MicroPE.Heap as H
import MicroPE.Options
import MicroPE.Runtime.Program

main :: IO ()
main = do
    opts <- parseOptions
    print opts
    print $ initialHeap (optITLow opts, optITHigh opts) H.empty