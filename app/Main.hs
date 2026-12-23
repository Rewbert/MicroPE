module Main (main) where

import qualified Data.Map as M
import System.Exit (exitFailure)

import MicroPE.Options
import MicroPE.Load
import MicroPE.Heap.Ptr
import MicroPE.Runtime.Machine
import MicroPE.Runtime.Program
import REPL.REPL

main :: IO ()
main = do
    opts <- parseOptions
    (program, machine, root, nameMap) <- load opts

    success <- runTheRepl opts root nameMap program machine
    if success then return () else exitFailure

runTheRepl :: Options -> Ptr -> M.Map String Ptr -> Program -> Machine -> IO Bool
runTheRepl opts root nameMap program machine = do
    let session = if optBatch opts then batch else repl >> return True
    (success, _) <- runEval (runREPL session (newREPLSt (MicroPE.Runtime.Program.combVersion program) root nameMap)) (opts, known program) machine
    return success
