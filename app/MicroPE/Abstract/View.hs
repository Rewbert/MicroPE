{-# LANGUAGE PatternSynonyms #-}
module MicroPE.Abstract.View
    ( V(..)
    , Shape(..)
    , view
    , pattern (:@)
    , pattern Cmb
    , pattern Foreign
    , pattern K
    , pattern I
    , pattern B
    , pattern C
    , pattern P
    , pattern Y
    ) where

import qualified Data.IntSet as IS

import MicroPE.Heap (Heap)
import qualified MicroPE.Heap as H
import MicroPE.Heap.Ptr
import MicroPE.Node

-- | The view of a cell. We store both the underlying pointer into the heap, and
-- a Shape value, denoting the shape of the stored node
data V = V { vPtr :: Ptr, vShape :: Shape }

-- | The shape of a cell
data Shape
    = Comb String        -- ^ Primitive combinator
    | ForeignHead String -- ^ Foreign symbol
    | Ap V V             -- ^ Application
    | Pending            -- ^ Reserved cell whose contents are not yet decided
    | Other              -- ^ Any node that the rules never need to know about

-- | View a cell of the heap
view :: IS.IntSet -> Heap -> Ptr -> V
view pending h = go IS.empty
  where
    -- seen guards against cycles of indirections
    go seen p@(Ptr i)
        | i `IS.member` pending = V p Pending
        | i `IS.member` seen    = V p Other
        | otherwise = case H.lookup p h of
            Ind q         -> go (IS.insert i seen) q
                          -- The recursive calls to go are lazy
            App f a       -> V p (Ap (go IS.empty f) (go IS.empty a))
            Lit (LPrim c) -> V p (Comb c)
            Lit (LForImp name) -> V p (ForeignHead name)
            _             -> V p Other

infixl 9 :@

-- | Match an application
pattern (:@) :: V -> V -> V
pattern f :@ a <- V _ (Ap f a)

-- | Match a primitive combinator
pattern Cmb :: String -> V
pattern Cmb c <- V _ (Comb c)

pattern Foreign :: String -> V
pattern Foreign name <- V _ (ForeignHead name)

pattern K, I, B, C, P, Y :: V
pattern K <- Cmb "K"
pattern I <- Cmb "I"
pattern B <- Cmb "B"
pattern C <- Cmb "C"
pattern P <- Cmb "P"
pattern Y <- Cmb "Y"
