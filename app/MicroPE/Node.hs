{-# LANGUAGE PatternSynonyms #-}
module MicroPE.Node where

import MicroPE.Heap.Ptr
import MicroPE.ArrayHeap.Ptr

-- | Literals
data Lit
    = LInt Int
    | LDouble Double
    | LUStr String   -- ^ Bytes represented by characters in the range 0–255
    | LPrim String   -- ^ Combinator or other primitive
    | LForImp String -- ^ Foreign import, name
    deriving (Eq, Ord)

instance Show Lit where
    show = renderLit

-- | Render a literal in the format it is found in the compiler output
renderLit :: Lit -> String
renderLit l = case l of
    LInt i      -> '#' : show i
    LDouble d   -> '&' : show d
    LUStr str   -> 'u' : '-' : show str
    LPrim str   -> str
    LForImp str -> '^' : str

-- I should enumerate all the combinators here, I guess?

-- | Node definition. The App and Ind constructors carry pointers into
-- a heap, whereas the Array node has a pointer into an 'array heap'
data Node
    = App Ptr Ptr
    | Ind Ptr
    | Array ArrayPtr
    | Lit Lit
    | Dummy String
    deriving (Eq)

instance Show Node where
    show = renderNode

renderNode :: Node -> String
renderNode n = case n of
    App (Ptr i) (Ptr j) -> concat [show i, "@", show j]
    Ind (Ptr i)         -> concat ["*", show i]
    Array (ArrayPtr i)  -> concat ["<array>", show i]
    Lit l               -> renderLit l
    Dummy d             -> concat ["dummy-", d]

-- * Primitive combinators

-- | These are primitive combinators for which the runtime system has distinct
-- nodes and special cases for.
primitives :: [String]
primitives = [ 
               -- * Combinators
               "S" -- 0
             , "K" -- 1
             , "I" -- 2
             , "B" -- 3
             , "C" -- ...
             , "S'"
             , "B'"
             , "C'"
             , "A"
             , "U"
             , "Y" -- 10
             , "Z"
             , "P"
             , "R"
             , "O"
             , "K2"
             , "K3"
             , "K4"
             , "C'B"
             , "BININT1"
             , "BININT2" -- 20
             , "UNINT1"
             , "UNDBL1"
             , "BINDBL2"
             , "BINDBL1"
             , "BINBS2"
             , "BINBS1"
             -- * Primitives
             , "+"
             , "-"
             , "*"
             , "quot" -- 30
             , "rem"
             , "subtract"
             , "neg"
             , "=="
             , "/="
             , "<"
             , "<="
             , ">"
             , ">="
             , "f+" -- 40
             , "f-"
             , "f*"
             , "f/"
             , "fneg"
             , "f=="
             , "f/="
             , "f<"
             , "f<="
             , "f>"
             , "f>="
             , "fshow"
             , "fread"
             , "itof"
             , "uquot"
             , "urem"
             , "and"
             , "or"
             , "xor" -- 60
             , "shl"
             , "shr"
             , "ashr"
             , "inv"
             , "popcount"
             , "clz"
             , "ctz"
             , "fp+"
             , "fp2bs"
             , "bs2fp"
             , "bsreplicate"
             , "bsindex"
             , "tailUTF8"
             , "packCString"
             , "packCStringLen"
             , "toDbl"
             , "u<"
             , "u<="
             , "u>"
             , "u>=" -- 70
             , "seq"
             , "scmp"
             , "icmp"
             , "ucmp"
             , "sequal"
             , "chr"
             , "ord"
             , "IO.>>="
             , "IO.>>='"
             , "IO.>>" -- 80
             , "IO.return"
             , "IO.getArgRef"
             , "IO.performIO"
             , "IO.gc"
             , "rnf" -- this one is weird, there are two variants. Email Lennart
             , "newCAStringLen"
             , "peekCAString"
             , "peekCAStringLen"
             , "toPtr"
             , "toInt" -- 90
             , "toFunPtr"
             , "A.alloc"
             , "A.copy"
             , "A.size"
             , "A.read"
             , "A.write"
             , "A.=="
             , "fp2p"
             , "fpnew"
             , "fpfin" -- 100
             --- these are not in the primitives files
             , "IO.stdin"
             , "IO.stdout"
             , "IO.stderr"
             , "equal"
             , "compare"
             , "fromUTF8"
             , "toUTF8"
             , "headUTF8"
             , "IO.C'BIND"
             , "IO.serialize" -- 110
             , "IO.print"
             , "IO.deserialize"
             , "IO.getTimeMilli"
             , "raise"
             , "catch"
             , "dynsym"
             ,"bs++"
             ,"bs++."
             ,"bs+++"
             ,"bs==" -- 120
             ,"bs/="
             ,"bs<"
             ,"bs<="
             ,"bs>"
             ,"bs>="
             ,"bscmp" 
             ,"bspack"
             ,"bsunpack"
             ,"bslength"
             ,"bssubstr" -- 130
             , "nounroll"
             , "observe"
             , "unrollifstatic"
             ]
