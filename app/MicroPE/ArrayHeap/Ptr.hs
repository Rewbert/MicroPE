module MicroPE.ArrayHeap.Ptr (ArrayPtr(..)) where

-- | Pointer to an array in the array heap.
newtype ArrayPtr = ArrayPtr Int deriving (Eq, Ord, Show)
