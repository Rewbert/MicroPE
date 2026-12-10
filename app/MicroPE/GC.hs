module MicroPE.GC (gcWithAdditionalRoots, gc, collect, live) where

import Control.Monad.State
import qualified Data.IntSet as IS

import MicroPE.Heap (Heap)
import qualified MicroPE.Heap as H
import MicroPE.Heap.Ptr
import MicroPE.Node
import MicroPE.Runtime.Machine

-- NOTE: arrays are currenty never collected, as that would require a cleverer GC

-- | Collect garbage, retaining everything reachable from the given root set, as well
-- as from the machine and program components.
gcWithAdditionalRoots :: [Ptr] -> Eval ()
gcWithAdditionalRoots additional = do
  rs <- allRoots
  modify $ \m -> m { heap = collect (additional ++ rs) (heap m) }

-- | Collect garbage, retaining everything reachable from the machine and program roots
gc :: Eval ()
gc = gcWithAdditionalRoots []

-- | Remove all cells not reachable from the given roots. Indirections are
-- short-circuited, and only survive if they are roots themselves.
collect :: [Ptr] -> Heap -> Heap
collect rs h = H.restrict (live rs h) shortcut h
  where
    shortcut (App f a) = App (H.follow f h) (H.follow a h)
    shortcut (Ind p)   = Ind (H.follow p h)
    shortcut n         = n

-- | The cells reachable from the given roots, looking through indirections
-- NOTE: treats arrays as a leaf, whereas we might want to follow the arrays and include their counts, etc...
-- I will think more about this. Or rather, I know I want to do this, but I am postponing doing it.
live :: [Ptr] -> Heap -> IS.IntSet
live rs h = go IS.empty rs
  where
    go s [] = s
    go s (p@(Ptr i) : ps)
      | i `IS.member` s = go s ps
      | otherwise       = go (IS.insert i s) (children (H.lookup p h) ++ ps)

    children (App f a) = [H.follow f h, H.follow a h]
    children (Ind p)   = [H.follow p h]
    children _         = []
