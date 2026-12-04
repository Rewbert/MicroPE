{-# LANGUAGE PatternSynonyms #-}
module MicroPE.Abstract.Rules
    ( Term(..)
    , (.@)
    , comb
    , optS
    , optB
    , optC
    ) where

import MicroPE.Abstract.View
import MicroPE.Heap.Ptr

-- | A term to build
data Term
    = TPtr Ptr
    | TComb String
    | TApp Term Term
    deriving (Eq, Show)

infixl 9 .@

-- | Application
(.@) :: Term -> Term -> Term
(.@) = TApp

-- | A primitive combinator
comb :: String -> Term
comb = TComb

-- | Refer to a viewed cell
ptr :: V -> Term
ptr = TPtr . vPtr

-- I am surprised with how nice these rules turned out with this representation

-- | S e1 e2, optimised
optS :: V -> V -> Term
optS K               _         = comb "I"                             -- S K e           = I
optS (K :@ e1)       (K :@ e2) = comb "K" .@ (ptr e1 .@ ptr e2)       -- S (K e1) (K e2) = K (e1 e2)
optS (K :@ e1)       I         = ptr e1                               -- S (K e1) I      = e1
optS (K :@ e1)       e2        = optB e1 e2                           -- S (K e1) e2     = B e1 e2
optS e1              (K :@ e2) = optC e1 e2                           -- S e1 (K e2)     = C e1 e2
optS (B :@ e1 :@ e2) e3        = comb "S'" .@ ptr e1 .@ ptr e2 .@ ptr e3 -- S (B e1 e2) e3 = S' e1 e2 e3
optS e1              e2        = comb "S" .@ ptr e1 .@ ptr e2

-- | C e1 e2, optimised
optC :: V -> V -> Term
optC (B :@ e1 :@ e2) e3 = comb "C'" .@ ptr e1 .@ ptr e2 .@ ptr e3 -- C (B e1 e2) e3 = C' e1 e2 e3
optC (C :@ I :@ e2)  e3 = comb "P" .@ ptr e2 .@ ptr e3            -- C (C I e2) e3  = P e2 e3
optC e1              e2 = comb "C" .@ ptr e1 .@ ptr e2

-- | B e1 e2, optimised
optB :: V -> V -> Term
optB (B :@ K) P            = comb "O"   -- B (B K) P     = O
optB Y        (B :@ K :@ e) = ptr e     -- B Y (B K e)   = e
optB C        (C :@ I)     = comb "P"   -- B C (C I)     = P
optB I        e            = ptr e      -- B I e         = e
optB e1       e2           = comb "B" .@ ptr e1 .@ ptr e2
