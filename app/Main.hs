module Main (main) where

import MicroPE.Options

main :: IO ()
main = do
    opts <- parseOptions
    print opts