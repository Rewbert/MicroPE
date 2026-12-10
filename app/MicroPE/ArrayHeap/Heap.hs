module MicroPE.ArrayHeap.Heap
    ( ArrayHeap
    , empty
    , alloc
    , copy
    , size
    , elements
    , readAt
    , writeAt
    , restrict
    ) where

import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS

import MicroPE.Heap.Ptr
import MicroPE.ArrayHeap.Ptr
import MicroPE.Roots

-- | Arrays contain pointers into the graph heap.
data ArrayHeap = ArrayHeap
    { arrays :: IM.IntMap (IM.IntMap Ptr)
    , next   :: !Int
    }

-- | Roots needed to be kept alive by the garbage collector
instance Roots ArrayHeap where
    roots = concatMap IM.elems . IM.elems . arrays

empty :: ArrayHeap
empty = ArrayHeap IM.empty 0

-- | Allocate an array with each element pointing to the initial value.
alloc :: Int -> Ptr -> ArrayHeap -> (ArrayPtr, ArrayHeap)
alloc len initial h
    | len < 0 = error "A.alloc: negative size"
    | otherwise =
        let i = next h
            xs = IM.fromAscList [(ix, initial) | ix <- [0 .. len - 1]]
        in (ArrayPtr i, h { arrays = IM.insert i xs (arrays h), next = i + 1 })

-- | Get the elements of an allocated array.
elements :: ArrayPtr -> ArrayHeap -> IM.IntMap Ptr
elements (ArrayPtr i) h = case IM.lookup i (arrays h) of
    Just xs -> xs
    Nothing -> error $ "array not allocated: " <> show i

-- | Copy an array, sharing its element pointers.
copy :: ArrayPtr -> ArrayHeap -> (ArrayPtr, ArrayHeap)
copy source h =
    let xs = elements source h
        i = next h
    in (ArrayPtr i, h { arrays = IM.insert i xs (arrays h), next = i + 1 })

-- | Return the number of elements in an array.
size :: ArrayPtr -> ArrayHeap -> Int
size a = IM.size . elements a

-- | readAt arrayPtr index arrayHeap
-- Read the cell at location index from array arrayPtr
readAt :: ArrayPtr -> Int -> ArrayHeap -> Ptr
readAt i ix h = case IM.lookup ix (elements i h) of
    Just p  -> p
    Nothing -> error "A.read: index out of bounds"

-- | writeAt arrayPtr index ptr arrayHeap
-- | Write ptr to the array arrayPtr, at location index
writeAt :: ArrayPtr -> Int -> Ptr -> ArrayHeap -> ArrayHeap
writeAt a@(ArrayPtr i) ix p h =
    let xs = elements a h
    in if IM.member ix xs
       then h { arrays = IM.insert i (IM.insert ix p xs) (arrays h) }
       else error "A.write: index out of bounds"

-- | Keep the specified arrays and rewrite their element pointers.
restrict :: IS.IntSet -> (Ptr -> Ptr) -> ArrayHeap -> ArrayHeap
restrict keep f h =
    h { arrays = fmap (fmap f) (IM.restrictKeys (arrays h) keep) }
