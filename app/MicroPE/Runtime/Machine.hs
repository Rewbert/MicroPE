module MicroPE.Runtime.Machine where

import MicroPE.Heap as H
import MicroPE.Node as N
import MicroPE.Options

data Env = Env
    { heap :: Heap 

    , stack :: [Ptr] -- ^ Stack of traversed nodes as we've followed the left-most spine of the tree

    , stk   :: [Ptr] -- scratch stack

    , stats :: Stats -- ^ Statistics gathered during partial evaluation/reduction

    , constants :: Constants -- ^ Constant nodes, allocated once at start
    }

data Stats = Stats
    { numreductions :: Int -- ^ Total number of reductions performed
    -- add more
    }

-- | These are nodes that will be allocated and never garbage collected.
-- They contain the int table, the primitive combinator nodes, and some nodes that will be
-- returned often. E.g. == returning true or false, will naturally return these constant markers
-- rather than always allocate a cell for their result.
data Constants = Constants
    { intTable :: [Ptr]

    , primitives :: [Ptr]

    , combTrue  :: Ptr
    , combFalse :: Ptr
    
    , combLT :: Ptr
    , combGT :: Ptr
    , combEQ :: Ptr

    , combIOReturn :: Ptr
    , combIOBind   :: Ptr
    , combIOThen   :: Ptr
    , combIOCCBind :: Ptr
    , combIOHBind  :: Ptr

    , combBININT2 :: Ptr
    , combBININT1 :: Ptr
    , combUNINT1  :: Ptr
    , combUNDBL1  :: Ptr
    , combBINBS2  :: Ptr
    , combBINBS1  :: Ptr

    , combUnit :: Ptr
    } deriving Show

-- | Set up the initial heap with the constant leaf nodes allocated, and the
-- Constants object that holds pointers to these nodes. This will be used to
-- gather roots during garbage collection, as we don't want the constant
-- nodes to be garbage collected.
initialHeap :: Options -> (Constants, Heap)
initialHeap opts =
        -- Allocate the primitive nodes
    let (primPtrs, combHeap) = allocMany (map (Lit . LPrim) N.primitives) H.empty

        -- Allocate the int table
        (itPtrs, itHeap) = allocMany (map (Lit . LInt) [optITLow opts .. optITHigh opts]) combHeap

        z = lookupPtr (Lit (LPrim "Z")) itHeap
        a = lookupPtr (Lit (LPrim "A")) itHeap -- true
        k = lookupPtr (Lit (LPrim "K")) itHeap -- false

        -- allocate and retain handles to the comparison results
        (lt,h) = alloc (App z k) itHeap
        (gt,h') = alloc (App k a) h
        (eq,h'') = alloc (App k k) h'

        -- set up the constant object
        consts = Constants
            { intTable = itPtrs
            , MicroPE.Runtime.Machine.primitives = primPtrs
            
            , combTrue = a
            , combFalse = k
            
            , combLT = lt
            , combGT = gt
            , combEQ = eq

            , combIOReturn = lookupPtr (Lit (LPrim "IO.return")) h''
            , combIOBind   = lookupPtr (Lit (LPrim "IO.>>=")) h''
            , combIOThen   = lookupPtr (Lit (LPrim "IO.>>")) h''
            , combIOCCBind = lookupPtr (Lit (LPrim "IO.C'BIND")) h''
            , combIOHBind  = lookupPtr (Lit (LPrim "IO.>>='")) h''

            , combBININT2  = lookupPtr (Lit (LPrim "BININT2")) h''
            , combBININT1  = lookupPtr (Lit (LPrim "BININT1")) h''
            , combUNINT1   = lookupPtr (Lit (LPrim "UNINT1")) h''
            , combUNDBL1   = lookupPtr (Lit (LPrim "UNDBL1")) h''
            , combBINBS2   = lookupPtr (Lit (LPrim "BINBS2")) h''
            , combBINBS1   = lookupPtr (Lit (LPrim "BINBS1")) h''

            , combUnit = lookupPtr (Lit (LPrim "I")) h''
            }
    in (consts, h'')