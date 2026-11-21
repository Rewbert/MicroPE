module MicroPE.Runtime.Machine where

import MicroPE.Heap as H
import MicroPE.Node as N
import MicroPE.Options

data Env = Env
    { heap :: Heap 

    , stack :: [Ptr] -- ^ Stack of traversed nodes as we've followed the left-most spine of the tree

    , stk   :: [Ptr] -- scratch stack

    , stats :: Stats -- ^ Statistics gathered during partial evaluation/reduction

    }

data Stats = Stats
    { numreductions :: Int -- ^ Total number of reductions performed
    -- add more
    }