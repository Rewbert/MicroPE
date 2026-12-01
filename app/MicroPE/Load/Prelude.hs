module MicroPE.Load.Prelude where

import qualified Data.IntMap as IM
import qualified Data.Map as M

import MicroPE.Heap
import MicroPE.Node as N
import MicroPE.Runtime.Program

-- | Set up the initial heap with the constant leaf nodes allocated, and the
-- Constants object that holds pointers to these nodes. This will be used to
-- gather roots during garbage collection, as we don't want the constant
-- nodes to be garbage collected.
allocPrelude :: (Int, Int) -> Heap -> (Known, Heap)
allocPrelude (itLow, itHigh) initHeap =
        -- Allocate the primitive nodes
    let (primPtrs, combHeap) = allocMany (map (Lit . LPrim) N.primitives) initHeap

        -- Allocate the int table
        constInts = [itLow .. itHigh]
        (itPtrs, itHeap) = allocMany (map (Lit . LInt) constInts) combHeap

        z = lookupPtr (Lit (LPrim "Z")) itHeap
        a = lookupPtr (Lit (LPrim "A")) itHeap -- true
        k = lookupPtr (Lit (LPrim "K")) itHeap -- false

        -- allocate and retain handles to the comparison results
        (lt,h) = alloc (App z k) itHeap
        (gt,h') = alloc (App k a) h
        (eq,h'') = alloc (App k k) h'

        -- set up the constant object
        consts = Known
            { intTable = IM.fromList $ zip constInts itPtrs
            , MicroPE.Runtime.Program.primitives = M.fromList $ zip N.primitives primPtrs
            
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