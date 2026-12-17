module MicroPE.Residual (mkReturn, mkBind, mkThen, primitiveAction) where

import Control.Monad (foldM)
import Control.Monad.Reader (asks)

import MicroPE.Heap.Ptr
import MicroPE.Runtime.Machine
import MicroPE.Runtime.Program (prim)

-- | Build "IO.return @ v"
mkReturn :: Ptr -> Eval Ptr
mkReturn v = primitiveAction "IO.return" [v]

-- | Build "IO.>>= m k"
mkBind :: Ptr -> Ptr -> Eval Ptr
mkBind m k = primitiveAction "IO.>>=" [m, k]

-- | Build "IO.>> m n"
mkThen :: Ptr -> Ptr -> Eval Ptr
mkThen m n = primitiveAction "IO.>>" [m, n]

-- | Build an application of a primitive to its arguments.
primitiveAction :: String -> [Ptr] -> Eval Ptr
primitiveAction name args = do
    p <- asks (prim name . snd)
    foldM new_app p args
