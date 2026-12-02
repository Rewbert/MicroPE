module MicroPE.Load where

import System.Directory

import qualified Data.IntMap as IM

import MicroPE.Load.Prelude
import MicroPE.Load.Parse
import MicroPE.Runtime.Machine
import MicroPE.Runtime.Program
import MicroPE.Heap
import MicroPE.Options

-- | Load the combinator file into the machine state
load :: Options -> IO (Program, Machine, Ptr, IM.IntMap Ptr)
load opts = do
    file <- readInput opts

    let (program, heap') = setupProgram opts -- (Program, Heap)
    
    (root, machine, nameMap) <- parseComb file (opts, known program) (mkMachine heap')
    return (program, machine, root, nameMap)

-- | Read the combinator files that should be partially evaluated, and return
-- its contents as a string.
readInput :: Options -> IO String
readInput opts = do
    b <- doesFileExist (optInput opts)
    if b
        then readFile (optInput opts)
        else error $ "the input file " <> (optInput opts) <> " does not exist"

-- | Setup the constant part of the program, i.e the 'prelude', constant nodes
setupProgram :: Options -> (Program, Heap)
setupProgram opts =
    let (k, h) = allocPrelude (optITLow opts, optITHigh opts) MicroPE.Heap.empty
    in (mkProgram k (error "names map, do not evaluate me"), h)

