{-# LANGUAGE PatternSynonyms #-}
module MicroPE.Node where

import MicroPE.Heap.Ptr

-- | Literals
data Lit
    = LInt Int
    | LDouble Double
    | LUStr String       -- ^ UTF-8 encoded string
    | LPrim String       -- ^ Combinator or other primitive
    | LForImp String Int -- ^ Foreign import, name and arity
    deriving (Eq, Ord, Show)

-- | Render a literal in the format it is found in the compiler output
renderLit :: Lit -> String
renderLit l = case l of
    LInt i        -> '#' : show i
    LDouble d     -> '&' : show d
    LUStr str     -> 'u' : '-' : show str
    LPrim str     -> str
    LForImp str _ -> '^' : str


pattern S :: Node
pattern S = Lit (LPrim "S")

-- I should enumerate all the combinators here, I guess?

-- | Node definition. The App and Ind constructors carry pointers into
-- a heap, whereas the Array node has a pointer into an 'array heap'
data Node
    = App Ptr Ptr
    | Ind Ptr
    | Array Int
    | Lit Lit
    | Dummy String