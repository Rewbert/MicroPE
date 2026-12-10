module MicroPE.Heap (
    Heap,
    Ptr,
    empty,
    lookup,
    safeLookup,
    lookupPtr,
    follow,
    alloc,
    allocMany,
    allocShared,
    allocManyShared,
    isAllocated,
    size,
    update,
    restrict
) where

import Prelude hiding (lookup)

import qualified Data.List as DL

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

instance Show Heap where
    show Heap{ cells = c } = unlines $ map (\(i,v) -> concat [show i, " -> ", show v]) $ IM.toList c

empty :: Heap
empty = Heap IM.empty 0 IM.empty

-- | Look up the node located at a particular allocated cell.
-- Will throw an error if the cell is not allocated.
lookup      :: Ptr -> Heap -> Node
lookup (Ptr i) h = case IM.lookup i (cells h) of
    Just n  -> n
    Nothing -> error $ "lookup failed: cell" ++ show i ++ " not allocated"

-- | Look up the node located at a particular allocated cell.
-- Returns Nothing if the cell is not allocated.
safeLookup :: Ptr -> Heap -> Maybe Node
safeLookup (Ptr i) h = IM.lookup i (cells h)

-- | Look up the cell in which a primitive node is allocated. Throws an error if
-- the queried node is an application. You are not really meant to use this, but
-- in rare occasions it might be needed
lookupPtr :: Node -> Heap -> Ptr
lookupPtr n@(App _ _) _ = error $ "can only look up the cell of primitive nodes, not applications such as: " ++ show n
lookupPtr n Heap{ cells = c } =
    case DL.find (\(_,n') -> n == n') $ IM.assocs c of
        Just (i,_) -> Ptr i
        Nothing -> error $ "node is not allocated: " ++ show n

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

-- | Given an allocation function, fold it over a list of nodes to allocate and
-- return the list of pointers into the heap, and the final heap.
allocManyGeneric :: (Node -> Heap -> (Ptr, Heap)) -> [Node] -> Heap -> ([Ptr], Heap)
allocManyGeneric f xs h =
    let (ptrs, finHeap) = DL.foldl' (\(ps, heap) n -> let (ptr, h') = f n heap
                                                      in (ptr : ps, h')) ([], h) xs
    in (reverse ptrs, finHeap)

allocMany :: [Node] -> Heap -> ([Ptr], Heap)
allocMany = allocManyGeneric alloc

-- | Allocate a cell on the heap for the given node, unless the given node is
-- an application node and the application is already allocated
allocShared :: Node -> Heap -> (Ptr, Heap)
allocShared n h = case queryIndex n (apps h) of
    Just p -> (p, h)
    Nothing -> alloc n h

allocManyShared :: [Node] -> Heap -> ([Ptr], Heap)
allocManyShared = allocManyGeneric allocShared

-- | Check whether a cell is allocated on the heap
isAllocated :: Ptr -> Heap -> Bool
isAllocated (Ptr i) Heap{ cells = c } = IM.member i c

-- | Return the number of allocated cells
size :: Heap -> Int
size Heap{ cells = c } = IM.size c

-- | Update the contents of a previously allocated cell. The hash consing index is
-- maintained across the operation.
--
-- NOTE: Maybe I can rewrite this to a one-liner, since the only difference is what is done to the index.
-- The index implements no-ops in the relevant places...
update :: Ptr -> Node -> Heap -> Heap
update p@(Ptr i) n h@Heap{ cells = c, apps = apps' } =
    case (n, lookup p h) of
        (App _ _, n'@(App _ _)) -> h { cells = IM.insert i n c, apps = index p n (unindex p n' apps') }
        (_      , n'@(App _ _)) -> h { cells = IM.insert i n c, apps = unindex p n' (apps h) }
        (App _ _, _)            -> h { cells = IM.insert i n c, apps = index p n apps' }
        (_      , _)            -> h { cells = IM.insert i n c }

-- | Restrict the heap to the given set of cells, rewriting each surviving node
-- with the given function. The hash-consing index is rebuilt from the result.
restrict :: IS.IntSet -> (Node -> Node) -> Heap -> Heap
restrict keep f h =
    let c' = IM.map f (IM.restrictKeys (cells h) keep)
    in h { cells = c', apps = IM.foldlWithKey' (\hci i n -> index (Ptr i) n hci) IM.empty c' }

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
            Just s -> let s' = IS.delete i s
                      in if IS.null s'
                           then IM.insert f (IM.delete a m) hci
                           else IM.insert f (IM.insert a (IS.delete i s) m) hci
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