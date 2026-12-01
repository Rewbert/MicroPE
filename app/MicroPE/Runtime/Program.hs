module MicroPE.Runtime.Program where

import qualified Data.Map as M
import qualified Data.IntMap as IM

import MicroPE.Heap.Ptr

data Program = Program
    { known :: Known            -- ^ Known nodes, allocated just once
    , names :: M.Map String Ptr -- ^ Names which will associate a source-level
                                --   name with the heap cell at which its root can be found.
    }

-- | These are nodes that will be allocated and never garbage collected.
-- They contain the int table, the primitive combinator nodes, and some nodes that will be
-- returned often. E.g. == returning true or false, will naturally return these constant markers
-- rather than always allocate a cell for their result.
data Known = Known
    { intTable :: IM.IntMap Ptr

    , primitives :: [Ptr]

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

constInt :: Int -> Program -> Ptr
constInt i p = case IM.lookup i (intTable $ known p) of
    Just ptr -> ptr
    Nothing  -> error $ "not allocated in the int table: " ++ show i