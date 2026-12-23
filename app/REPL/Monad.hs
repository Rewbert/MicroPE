module REPL.Monad where

import qualified Data.Map as M
import Control.Monad.State

import MicroPE.Heap.Ptr
import MicroPE.Runtime.Machine
import MicroPE.Runtime.Stats (Stats)
import MicroPE.Runtime.Program (CombVersion)

-- | State held by the REPL for the duration of a session
data REPLSt = REPLSt
    { definitions :: M.Map String Ptr -- ^ The names and cell location of all definitions
    , combVersion :: CombVersion
    , lastResult  :: Maybe Ptr        -- ^ If the last command produced a result on the heap, it
                                      -- is reachable through this pointer.
    , root        :: Ptr              -- ^ The root of the entire program
    , lastStats   :: Maybe (Stats, Stats) -- ^ Snapshots for the last transform command
    }

-- | Return all the roots that the REPL needs to preserve while
-- garbage collecting
replRoots :: REPLSt -> [Ptr]
replRoots REPLSt{ definitions = ds, root = r, lastResult = result } =
    r : M.elems ds ++ maybe [] (:[]) result

-- | Create an initial REPL state
newREPLSt :: CombVersion -> Ptr -> M.Map String Ptr -> REPLSt
newREPLSt version programRoot names =
    REPLSt { definitions = names
           , combVersion = version
           , lastResult  = Nothing
           , root        = programRoot
           , lastStats   = Nothing
           }

-- | The REPL monad wraps the underlying Eval monad, and adds a new state component
type REPL = StateT REPLSt Eval

-- | Run a REPL monad computation
runREPL :: REPL a -> REPLSt -> Eval a
runREPL repl st = evalStateT repl st
