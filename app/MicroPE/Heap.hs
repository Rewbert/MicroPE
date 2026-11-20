module MicroPE.Heap (
    Heap,
    Ptr,
    empty,
    lookup,
    follow,
    alloc,
    allocShared,
    update
) where

import Prelude hiding (lookup)

import MicroPE.Heap.Ptr
import MicroPE.Node

import qualified Data.IntMap as IM
import qualified Data.IntSet as IS

-- | The type used for the hash cons-index
type HCIndex = IM.IntMap (IM.IntMap IS.IntSet)

-- | Representation of a heap which can be used to build a graph
data Heap = Heap
    { cells :: IM.IntMap Node -- ^ The allocated cells, containing nodes
    , next  :: !Int           -- ^ The next free cell
    , apps  :: HCIndex        -- ^ A reverse-index from an applications contents to the cells that hold it
    }

empty :: Heap
empty = Heap IM.empty 0 IM.empty

-- | Look up the node located at a particular allocated cell.
-- Will throw an error if the cell is not allocated.
lookup      :: Ptr -> Heap -> Node
lookup (Ptr i) h = case IM.lookup i (cells h) of
    Just n  -> n
    Nothing -> error $ "lookup failed: cell" ++ show i ++ " not allocated"

-- | Follow a heap pointer through a chain of indirection nodes.
-- Stops chasing when the given pointer does not point to an indirection
-- node.
follow :: Ptr -> Heap -> Ptr
follow p h = case lookup p h of
    Ind p' -> follow p' h
    _     -> p

-- | Allocate a cell on the heap for the given node
alloc :: Node -> Heap -> (Ptr, Heap)
alloc node Heap{ cells = c, next = n, apps = a} =
    let c' = IM.insert n node c
        next' = n + 1
        apps' = index (Ptr n) node a
    in (Ptr n, Heap c' next' apps')

-- | Allocate a cell on the heap for the given node, unless the given node is
-- an application node and the application is already allocated
allocShared :: Node -> Heap -> (Ptr, Heap)
allocShared n h = case queryIndex n (apps h) of
    Just p -> (p, h)
    Nothing -> alloc n h

-- | Update the contents of a previously allocated cell. The hash consing index is
-- maintained across the operation.
update :: Ptr -> Node -> Heap -> Heap
update p@(Ptr i) n h@Heap{ cells = c, apps = apps' } =
    case (n, lookup p h) of
        (App _ _, n'@(App _ _)) -> h { cells = IM.insert i n c, apps = index p n (unindex p n' apps') }
        (_      , n'@(App _ _)) -> h { cells = IM.insert i n c, apps = unindex p n' (apps h) }
        (App _ _, _)            -> h { cells = IM.insert i n c, apps = index p n apps' }
        (_      , _)            -> h { cells = IM.insert i n c }

-- * Index helpers

-- | index p n means that cell p was just allocated and made to contain n.
-- If n is an application node, the index is updated to indicate that the application
-- (f, a) is pointed to by p.
index :: Ptr -> Node -> HCIndex -> HCIndex
index (Ptr i) (App (Ptr f) (Ptr a)) hci =
    case IM.lookup f hci of
        Just m -> case IM.lookup a m of
            Just s  -> IM.insert f (IM.insert a (IS.insert i s) m) hci
            Nothing -> IM.insert f (IM.insert a (IS.singleton i) m) hci
        Nothing -> IM.insert f (IM.insert a (IS.singleton i) IM.empty) hci
index _ _ hci = hci

-- | Delete the application node from the index
-- Returns the index unchanged if the node is not an application node.
unindex :: Ptr -> Node -> HCIndex -> HCIndex
unindex (Ptr i) (App (Ptr f) (Ptr a)) hci =
    case IM.lookup f hci of
        Just m -> case IM.lookup a m of
            Just s -> IM.insert f (IM.insert a (IS.delete i s) m) hci
            Nothing -> hci
        Nothing -> hci
unindex _ _ hci = hci

-- | Query the hash-consing index whether the given node is already
-- allocated or not. Only returns a Just ptr if the node is an app, and the app
-- already exists in the index.
queryIndex :: Node -> HCIndex -> Maybe Ptr
queryIndex (App (Ptr f) (Ptr a)) hci = do
    m <- IM.lookup f hci
    s <- IM.lookup a m
    case IS.elems s of
        []    -> Nothing
        h : _ -> Just (Ptr h)
queryIndex _ _ = Nothing