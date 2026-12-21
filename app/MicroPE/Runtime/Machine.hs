{-# LANGUAGE TypeSynonymInstances #-}
module MicroPE.Runtime.Machine where

import Data.List

import Control.Monad.State
import Control.Monad.Reader

import MicroPE.Roots
import MicroPE.Node
import MicroPE.Heap
import qualified MicroPE.ArrayHeap.Heap as AH
import MicroPE.ArrayHeap.Ptr
import MicroPE.Options
    ( Options(optITHigh, optCollStats, optHashCons, optITLow) )
import MicroPE.Runtime.Program
import MicroPE.Runtime.Stats
import MicroPE.Runtime.Trace

-- | One observation per unary specialisation.
data Fusion
    = Awaiting Ptr Ptr          -- ^ Applied body and its dummy
    | Recorded Ptr Ptr Pattern  -- ^ Recursive cell, dummy and observed spine

-- | Arguments before and after the dummy.
data Pattern = Pattern [Ptr] [Ptr]

instance Roots Fusion where
    roots (Awaiting body x) = [body, x]
    roots (Recorded self x (Pattern pre post)) = self : x : pre ++ post

-- | Mutable state of the partial evaluator
data Machine = Machine
    { heap    :: Heap              -- ^ The heap in which we allocate cells
    , arrayHeap :: AH.ArrayHeap    -- ^ The heap in which we allocate arrays
    , frames  :: [[Ptr]]           -- ^ Stack frames, with the current one at the head of the list
    , stats   :: Stats             -- ^ Statistics gathered during partial evaluation/reduction
    , reductionTrace :: !Trace
    , counter :: Int               -- ^ Fresh name supply
    , virtualArrays :: [(Ptr, ArrayPtr)] -- ^ Arrays owned by the active specialisation
    , specialisingIO :: Bool       -- ^ An IO specialisation is active
    , fusion :: Maybe Fusion
    }

-- | The roots to preserve during GC are those that we find along the stack(s)
instance Roots Machine where
    roots m = nub $ concat (frames m) ++ map fst (virtualArrays m)
                 ++ roots (arrayHeap m) ++ foldMap roots (fusion m)

-- | Get all the roots for garbage collection
allRoots :: Eval [Ptr]
allRoots = do
    consts <- asks snd
    m <- get
    return $ roots consts <> roots m

-- | Create a machine state with a given heap
mkMachine :: Heap -> Machine
mkMachine h = Machine { heap    = h
                      , arrayHeap = AH.empty
                      , frames  = []
                      , stats   = emptyStats
                      , reductionTrace = emptyTrace
                      , counter = 0
                      , virtualArrays = []
                      , specialisingIO = False
                      , fusion = Nothing
                      }

-- | Update statistics when collection is enabled.
collectStats :: (Stats -> Stats) -> Eval ()
collectStats f = do
    enabled <- asks (optCollStats . fst)
    when enabled $ modify $ \m -> m { stats = f (stats m) }

-- | Eval monad. This is the 'main' monad used by the partial evaluator
type Eval = ReaderT (Options, Known) (StateT Machine IO)

-- | Run an eval computation, yielding both the result and the resulting machine
runEval :: Eval a -> (Options, Known) -> Machine -> IO (a, Machine)
runEval ev rdst m = runStateT (runReaderT ev rdst) m

-- | Create a new application node, and allocate it on the heap
-- Uses the hash-consing aware allocator, if the options say so
new_app :: Ptr -> Ptr -> Eval Ptr
new_app f a = do
    hc <- asks (optHashCons . fst)
    allocWith (if hc then allocShared else MicroPE.Heap.alloc) (App f a)

-- | Allocate a node
alloc :: Node -> Eval Ptr
alloc = allocWith MicroPE.Heap.alloc

-- | Allocate an array and its graph node.
allocArray :: Int -> Ptr -> Eval Ptr
allocArray len initial = do
    st <- get
    let (i, ah) = AH.alloc len initial (arrayHeap st)
    put $ st { arrayHeap = ah }
    MicroPE.Runtime.Machine.alloc (Array i)

readArray :: ArrayPtr -> Int -> Eval Ptr
readArray i ix = gets (AH.readAt i ix . arrayHeap)

copyArray :: ArrayPtr -> Eval Ptr
copyArray source = do
    st <- get
    let (i, ah) = AH.copy source (arrayHeap st)
    put $ st { arrayHeap = ah }
    MicroPE.Runtime.Machine.alloc (Array i)

arraySize :: ArrayPtr -> Eval Int
arraySize a = gets (AH.size a . arrayHeap)

writeArray :: ArrayPtr -> Int -> Ptr -> Eval ()
writeArray i ix p =
    modify $ \st -> st { arrayHeap = AH.writeAt i ix p (arrayHeap st) }

-- | Allocate a node on the heap, with a given allocator
allocWith :: (Node -> Heap -> (Ptr, Heap)) -> Node -> Eval Ptr
allocWith allocator n = do
    st <- get
    let (p,h) = allocator n (heap st)
    put $ st { heap = h }
    return p

-- | Convenience function to combine update with a (new) application node
goap :: Ptr -> Ptr -> Ptr -> Eval ()
goap ptr f a = MicroPE.Runtime.Machine.update ptr (App f a)

-- | Update the contents of a heap-allocated cell
update :: Ptr -> Node -> Eval ()
update ptr n = modify $ \st -> st { heap = MicroPE.Heap.update ptr n (heap st) }

-- | Fetch the fun component of an application node. Throws an error if the
-- node is not an application node.
fun :: Ptr -> Eval Ptr
fun ptr = fst <$> lookup_app ptr

-- | Fetch the arg component of an application node. Throws an error if the
-- node is not an application node.
arg :: Ptr -> Eval Ptr
arg ptr = snd <$> lookup_app ptr

-- | Set the function component of an application node
setfun :: Ptr -> Ptr -> Eval ()
setfun ptr f = update_app ptr $ \(_,a) -> App f a

-- | Set the argument component of an application node
setarg :: Ptr -> Ptr -> Eval ()
setarg ptr a = update_app ptr $ \(f,_) -> App f a

-- | Update a cell to be an indirection node
setind :: Ptr -> Ptr -> Eval ()
setind ptr x = MicroPE.Runtime.Machine.update ptr (Ind x)

-- | Follow a chain of indirection-nodes until the given pointer does not
-- point at an indirection
followInd :: Ptr -> Eval Ptr
followInd ptr = do
    st <- get
    case safeLookup ptr (heap st) of
        Just (Ind x) -> followInd x
        Just _       -> return ptr
        Nothing      -> error $ "Cell not allocated: " ++ show ptr

-- | Create an Int node, possibly returning one from the int table
mk_int :: Int -> Eval Ptr
mk_int i = do
    (opts,consts) <- ask
    if i >= optITLow opts && i <= optITHigh opts
        then return $ constInt i consts
        else MicroPE.Runtime.Machine.alloc (Lit (LInt i))

-- | Allocate a dummy node and return a pointer to it, and its name
freshDummy :: Eval (String, Ptr)
freshDummy = do
    n <- freshName
    p <- MicroPE.Runtime.Machine.alloc (Dummy n)
    return (n, p)

-- | Generate a fresh name to use for a dummy node
freshName :: Eval String
freshName = do
    st <- get
    put $ st { counter = counter st + 1 }
    return $ "d-" <> show (counter st)

-- * Helpers

-- | Helper for fun and arg, to factor out common code.
lookup_app :: Ptr -> Eval (Ptr, Ptr)
lookup_app ptr = do
    st <- get
    case safeLookup ptr (heap st) of
        Just (App f a) -> return (f, a)
        Just n         -> error $ "not an application node: " <> show n
        Nothing        -> error $ "error: cell not allocated: " <> show ptr

-- | Helper for setfun and setarg, to factor out common code
update_app :: Ptr -> ((Ptr, Ptr) -> Node) -> Eval ()
update_app ptr f = do
    new_node <- f <$> lookup_app ptr
    MicroPE.Runtime.Machine.update ptr new_node
