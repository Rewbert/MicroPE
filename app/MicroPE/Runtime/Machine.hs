module MicroPE.Runtime.Machine where

import Data.List.NonEmpty

import Control.Monad.Trans.State
import Control.Monad.Trans.Reader

import MicroPE.Heap
import MicroPE.Options
import MicroPE.Runtime.Program

-- | Mutable state of the partial evaluator
data Machine = Machine
    { heap   :: Heap           -- ^ The heap in which we allocate cells
    , frames :: NonEmpty [Ptr] -- ^ Stack frames, with the current one at the head of the list
    , stats  :: Stats          -- ^ Statistics gathered during partial evaluation/reduction
    }

-- | Runtime statistics
data Stats = Stats
    { numreductions :: Int -- ^ Total number of reductions performed
    -- add more
    }

type Eval = ReaderT (Options, Program) (StateT Machine IO)