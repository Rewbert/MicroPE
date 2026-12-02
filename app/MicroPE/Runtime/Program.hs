module MicroPE.Runtime.Program where

import qualified Data.Map as M
import qualified Data.IntMap as IM

import MicroPE.Heap.Ptr
import MicroPE.Roots

-- | Program object, which will hold the 'constant' values, and a map that
-- associates source-level identifiers to graph roots.
data Program = Program
    { known :: Known            -- ^ Known nodes, allocated just once
    , names :: M.Map String Ptr -- ^ Names which will associate a source-level
                                --   name with the heap cell at which its root can be found.
    }

-- | The roots to preserve during GC are the constants
instance Roots Program where
    roots p = roots (known p)

-- | Create a fresh Program object
mkProgram :: Known -> M.Map String Ptr -> Program
mkProgram = Program

-- | These are nodes that will be allocated and never garbage collected.
-- They contain the int table, the primitive combinator nodes, and some nodes that will be
-- returned often. E.g. == returning true or false, will naturally return these constant markers
-- rather than always allocate a cell for their result.
data Known = Known
    { intTable :: IM.IntMap Ptr

    , primitives :: M.Map String Ptr

    , combTrue  :: Ptr
    , combFalse :: Ptr
    
    , combLT :: Ptr
    , combGT :: Ptr
    , combEQ :: Ptr

    , combIOReturn :: Ptr
    , combIOBind   :: Ptr
    , combIOThen   :: Ptr
    , combIOCCBind :: Ptr
    , combIOHBind  :: Ptr

    , combBININT2 :: Ptr
    , combBININT1 :: Ptr
    , combUNINT1  :: Ptr
    , combUNDBL1  :: Ptr
    , combBINBS2  :: Ptr
    , combBINBS1  :: Ptr

    , combUnit :: Ptr
    } deriving Show

instance Roots Known where
    roots Known{ intTable = its
               , primitives = ps
               , combTrue = ct
               , combFalse = cf
               , combLT = clt
               , combGT = cgt
               , combEQ = ceq
               , combIOReturn = cior
               , combIOBind = ciob
               , combIOThen = ciot
               , combIOCCBind = ciocb
               , combIOHBind = ciohb
               , combBININT2 = cbi2
               , combBININT1 = cbi1
               , combUNINT1 = cui1
               , combUNDBL1 = cudbl1
               , combBINBS2 = cbs2
               , combBINBS1 = cbs1
               , combUnit = cunit
               } = IM.elems its <> M.elems ps <> [ct, cf, clt, cgt, ceq, cior, ciob, ciot, ciocb, ciohb, cbi2, cbi1, cui1, cudbl1, cbs2, cbs1, cunit]

-- | Fetch a constant Int from the int table
constInt :: Int -> Known -> Ptr
constInt i k = case IM.lookup i (intTable k) of
    Just ptr -> ptr
    Nothing  -> error $ "not allocated in the int table: " ++ show i

-- | Fetch the constant primitive node
prim :: String -> Known -> Ptr
prim str k = case M.lookup str (primitives k) of
    Just ptr -> ptr
    Nothing -> error $ "unknown primitive: " ++ str