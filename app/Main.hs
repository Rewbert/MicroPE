module Main (main) where

import qualified Data.Map as M

import MicroPE.Options
import MicroPE.Load
import MicroPE.Heap.Ptr
import MicroPE.Runtime.Machine
import MicroPE.Runtime.Program
import REPL.REPL

main :: IO ()
main = do
    opts <- parseOptions
    print opts

    (program, machine, root, nameMap) <- load opts

    m' <- runTheRepl opts root nameMap (known program) machine
    return ()

runTheRepl :: Options -> Ptr -> M.Map String Ptr -> Known -> Machine -> IO Machine
runTheRepl opts root nameMap known machine = do
    ((), m') <- runEval (runREPL repl (newREPLSt root nameMap)) (opts, known) machine
    return m'