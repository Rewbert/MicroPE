module Main (main) where

import MicroPE.Heap as H
import MicroPE.Options
import MicroPE.Load.Prelude

main :: IO ()
main = do
    opts <- parseOptions
    print opts
    print $ allocPrelude (optITLow opts, optITHigh opts) H.empty