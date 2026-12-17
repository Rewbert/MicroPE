module MicroPE.ArrayHeap.Materialise (materialise) where

import Control.Monad (foldM, forM, forM_)
import Control.Monad.Reader (asks)
import Control.Monad.State (gets, modify)
import qualified Data.IntMap.Strict as IM

import MicroPE.Abstract (abstract)
import qualified MicroPE.ArrayHeap.Heap as AH
import MicroPE.ArrayHeap.Ptr (ArrayPtr)
import MicroPE.Heap.Ptr
import MicroPE.Node (Node(Array))
import MicroPE.Residual (mkBind, mkThen, primitiveAction)
import MicroPE.Runtime.Machine
import MicroPE.Runtime.Program (combUnit)

type Snapshot = (Ptr, ArrayPtr, [(Int, Ptr)], String, Ptr)

-- Array references reachable through array contents are not followed yet.
materialise :: [(Ptr, ArrayPtr)] -> Eval Ptr -> Eval Ptr
materialise arrays next = do
    -- Capture the current elements and a dummy for each runtime array.
    snapshots <- forM arrays $ \(cell, array) -> do
        elements <- gets (IM.toAscList . AH.elements array . arrayHeap)
        (name, dummy) <- freshDummy
        return (cell, array, elements, name, dummy)

    -- Redirect references to the selected arrays while specialising the remainder.
    forM_ snapshots $ \(cell, _, _, _, dummy) -> setind cell dummy
    modify $ \m -> m { virtualArrays = filter (\entry -> entry `notElem` arrays) (virtualArrays m) }
    body <- next

    -- Initialise all arrays after allocating them, so they can refer to each other.
    initialised <- foldM addWrites body (reverse snapshots)
    allocated <- foldM addAllocation initialised (reverse snapshots)

    -- Restore the PE's graph cells after abstracting the runtime array dummies.
    forM_ snapshots $ \(cell, array, _, _, _) -> update cell (Array array)
    return allocated
  where
    -- | Prepend writes for the elements of one array.
    addWrites :: Ptr -> Snapshot -> Eval Ptr
    addWrites body (_, _, elements, _, dummy) =
        foldM (addWrite dummy) body (reverse elements)

    -- | Prepend a write of one element.
    addWrite :: Ptr -> Ptr -> (Int, Ptr) -> Eval Ptr
    addWrite dummy body (ix, value) = do
        index <- mk_int ix
        write <- primitiveAction "A.write" [dummy, index, value]
        mkThen write body

    -- | Bind an allocation around the initialisation and remainder.
    addAllocation :: Ptr -> Snapshot -> Eval Ptr
    addAllocation body (_, _, elements, name, _) = do
        len <- mk_int (length elements)
        unit <- asks (combUnit . snd)
        allocation <- primitiveAction "A.alloc" [len, unit]
        k <- abstract name body
        mkBind allocation k
