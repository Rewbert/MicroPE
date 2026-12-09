module REPL.Monad where

import qualified Data.Map as M
import Control.Monad.State

import MicroPE.Heap.Ptr
import MicroPE.Runtime.Machine

-- | State held by the REPL for the duration of a session
data REPLSt = REPLSt
    { definitions :: M.Map String Ptr }

-- | Create an initial REPL state
newREPLSt :: M.Map String Ptr -> REPLSt
newREPLSt names = REPLSt { definitions = names }

-- | The REPL monad wraps the underlying Eval monad, and adds a new state component
type REPL = StateT REPLSt Eval

-- | Run a REPL monad computation
runREPL :: REPL a -> REPLSt -> Eval a
runREPL repl st = evalStateT repl st