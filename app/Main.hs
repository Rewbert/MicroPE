module Main (main) where

import MicroPE.Heap as H
import MicroPE.Options
import MicroPE.Load

main :: IO ()
main = do
    opts <- parseOptions
    print opts

    (program, machine, root, nameMap) <- load opts
    print nameMap -- (heap machine)