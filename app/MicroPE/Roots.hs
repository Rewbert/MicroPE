module MicroPE.Roots where

import MicroPE.Heap.Ptr

-- | A typeclass for asking for GC roots
class Roots a where
    roots :: a -> [Ptr]