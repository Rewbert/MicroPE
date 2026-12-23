module MicroPE.Load where

import System.Directory
import Data.Char (chr)
import qualified Data.ByteString as BS

import qualified Data.IntMap as IM
import qualified Data.Map as M

import MicroPE.Load.Prelude
import MicroPE.Load.Parse
import MicroPE.Runtime.Machine
import MicroPE.Runtime.Program
import MicroPE.Heap
import MicroPE.Options

-- | Load the combinator file into the machine state
load :: Options -> IO (Program, Machine, Ptr, M.Map String Ptr)
load opts = do
    file <- map (chr . fromIntegral) . BS.unpack <$> BS.readFile (optInput opts)

    let (program, heap') = setupProgram opts -- (Program, Heap)
    
    (version, root, machine, labelMap) <- parseComb file (opts, known program) (mkMachine heap')
    nameMap <- loadNames opts labelMap

    return (program { combVersion = version }, machine, root, nameMap)

-- | Read the given file, after first checking whether it exists or not.
readInputFile :: FilePath -> IO String
readInputFile fp = do
    b <- doesFileExist fp
    if b
        then readFile fp
        else error $ "the input file " <> fp <> " does not exist"

-- | Setup the constant part of the program, i.e the 'prelude', constant nodes
setupProgram :: Options -> (Program, Heap)
setupProgram opts =
    let (k, h) = allocPrelude (optITLow opts, optITHigh opts) MicroPE.Heap.empty
    in (mkProgram V71 k, h)

-- | Build a map that associates each definition name with a pointer to a cell in
-- the graph where that definitions graph exists.
loadNames :: Options -> IM.IntMap Ptr -> IO (M.Map String Ptr)
loadNames opts labelMap = do
    file <- readInputFile (optNameFile opts)

    let nameMap = M.fromList $ map trans $ lines file
        output  = traverse (`IM.lookup` labelMap) nameMap

    case output of
        Just m -> return m
        Nothing -> error "ran into a problem while constructing the name map"
  where
    -- | Take a line of input, of the shape "<name>,number", and parse it
    trans :: String -> (String, Int)
    trans line = let name = takeWhile (/= ',') line
                     num  = read $ tail $ dropWhile (/= ',') line
                 in (name, num)
