module MicroPE.Abstract where

import Control.Monad.State

import MicroPE.Heap.Ptr
import MicroPE.Runtime.Machine

abstract :: String -> Ptr -> Eval Ptr
abstract dummyName root = runAbstract (abstract' dummyName root)

data AbsState = AbsState
    { memomap :: Int -- replace with correct
    }

newAbsState :: AbsState
newAbsState = AbsState { memomap = 0 }

type Abstract = StateT AbsState Eval

runAbstract :: Abstract a -> Eval a
runAbstract abs = evalStateT abs newAbsState

abstract' :: String -> Ptr -> Abstract Ptr
abstract' dummyName root = undefined