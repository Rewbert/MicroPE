module MicroPE.Abstract.Free (dependsOn) where

import qualified Data.IntMap as IM
import qualified Data.IntSet as IS

import MicroPE.GC (live)
import MicroPE.Heap (Heap)
import qualified MicroPE.Heap as H
import MicroPE.Heap.Ptr
import MicroPE.Node

-- | Given the name of a dummy and a root (and the underlying heap), returns all those
-- cells which ultimately can reach the dummy.
dependsOn :: String -> Ptr -> Heap -> IS.IntSet
dependsOn d root h = close seeds IS.empty
  where
    -- | reuse live from the GC module, to get the reachable cells from the root
    reachable :: [Int]
    reachable = IS.toList (live [root] h)

    -- | Look up the node in a given cell
    nodeOf :: Int -> Node
    nodeOf i = H.lookup (Ptr i) h

    -- | Immediate children of the node in a given cell
    succs :: Int -> [Ptr]
    succs i = case nodeOf i of
        App f a -> [f, a]
        Ind q   -> [q]
        _       -> []

    -- | Compute a map that maps a cell to cells that point to it
    preds :: IM.IntMap [Int]
    preds = IM.fromListWith (++)
        [ (j, [i]) | i <- reachable -- for every reachable node
                   , q <- succs i   -- let q be the list of its immediate successors
                   , let Ptr j = H.follow q h ]

    -- | Compute a list of all those pointers that contain dummy nodes
    seeds :: [Int]
    seeds = [ i | i <- reachable, isDummy (nodeOf i) ]

    -- | Is the given node a dummy?
    isDummy :: Node -> Bool
    isDummy (Dummy d') = d' == d
    isDummy _          = False

    -- | Search from the dummy nodes themselves, to find which nodes ultimately reach them.
    close :: [Int] -> IS.IntSet -> IS.IntSet
    close [] s = s
    close (i : is) s
        | i `IS.member` s = close is s
        | otherwise       = close (IM.findWithDefault [] i preds ++ is) (IS.insert i s)
