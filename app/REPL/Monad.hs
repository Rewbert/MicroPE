module REPL.Monad where

import qualified Data.Map as M
import Control.Monad.State

import MicroPE.Heap.Ptr
import MicroPE.Runtime.Machine

-- | State held by the REPL for the duration of a session
data REPLSt = REPLSt
    { definitions :: M.Map String Ptr -- ^ The names and cell location of all definitions
    , root        :: Ptr              -- ^ The root of the entire program
    }

-- | Create an initial REPL state
newREPLSt :: Ptr -> M.Map String Ptr -> REPLSt
newREPLSt programRoot names =
    REPLSt { definitions = names
           , root        = programRoot
           }

-- | The REPL monad wraps the underlying Eval monad, and adds a new state component
type REPL = StateT REPLSt Eval

-- | Run a REPL monad computation
runREPL :: REPL a -> REPLSt -> Eval a
runREPL repl st = evalStateT repl st