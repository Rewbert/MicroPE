module MicroPE.Abstract (abstract) where

import Control.Monad.State
import Control.Monad.Reader
import qualified Data.IntMap as IM
import qualified Data.IntSet as IS

import qualified MicroPE.Heap as H
import MicroPE.Heap.Ptr
import MicroPE.Node
import MicroPE.Runtime.Machine
import MicroPE.Runtime.Program (prim)
import MicroPE.Abstract.Free
import MicroPE.Abstract.Rules
import MicroPE.Abstract.View

-- | Bracket abstraction of the named dummy out of the graph rooted at the
-- given cell. The input graph is left untouched, meaning that we allocate new nodes but
-- never overwrite existing ones. The returned pointer is a pointer to the new
-- root.
abstract :: String -> Ptr -> Eval Ptr
abstract dummyName root = do
    h <- gets heap
    runAbstract (AbsEnv dummyName (dependsOn dummyName root h)) (absNode root)

-- | Non-changing environment used during abstraction
data AbsEnv = AbsEnv
    { dummy     :: String          -- ^ The dummy being abstracted
    , dependent :: IS.IntSet       -- ^ Input cells that reach the dummy
    }

-- | Changing envirnoment used during abstraction
data AbsState = AbsState
    { memo      :: IM.IntMap Ptr   -- ^ Input cell to result cell
    , pending   :: IS.IntSet       -- ^ Result cells reserved but not yet filled
    }

-- | A fresh state to use for abstraction
newAbsState :: AbsState
newAbsState = AbsState { memo = IM.empty, pending = IS.empty }

-- | The Abstract monad wraps the underlying Eval monad, but also adds the two
-- abstraction environments, AbsEnv and AbsState.
type Abstract = ReaderT AbsEnv (StateT AbsState Eval)

-- | Run the Abstraction monad
runAbstract :: AbsEnv -> Abstract a -> Eval a
runAbstract env m = evalStateT (runReaderT m env) newAbsState

-- | Run an Eval computation in the Abstract monad
liftEval :: Eval a -> Abstract a
liftEval = lift . lift

-- * Traversal

-- | Abstract the dummy out of a cell, memoised on the cell
absNode :: Ptr -> Abstract Ptr
absNode p0 = do
    p <- H.follow p0 <$> liftEval (gets heap)
    m <- gets memo
    case IM.lookup (idx p) m of
        Just r  -> return r -- have we already abstracted this sub-graph?
        Nothing -> do
            r <- absCell p
            modify $ \s -> s { memo = IM.insert (idx p) r (memo s) }
            return r

-- | Abstract the dummy out of a cell that is not an indirection
absCell :: Ptr -> Abstract Ptr
absCell p = do
    env <- ask
    n   <- H.lookup p <$> liftEval (gets heap)
    case n of
        -- If the graph does not reach the dummy, there is no point in abstracting over it
        _ | not (idx p `IS.member` dependent env) -> build (comb "K" .@ TPtr p)
        Dummy d | d == dummy env                  -> build (comb "I")
        App f a -> do
            r  <- reserve p
            f' <- absNode f
            a' <- absNode a
            v  <- viewer
            fill r (optS (v f') (v a')) -- this is actually applying the bracket rules
            unpend r
            return r
        _ -> error $ "abstract: unexpected node " <> show n

-- * Pending cells

-- | Reserve the result cell for an input cell, before its children are
-- abstracted. Back-edges to the input cell resolve to the reserved cell.
reserve :: Ptr -> Abstract Ptr
reserve p = do
    r <- liftEval (alloc (Dummy "<pending>"))
    modify $ \s -> s { memo    = IM.insert (idx p) r (memo s)
                     , pending = IS.insert (idx r) (pending s) }
    return r

unpend :: Ptr -> Abstract ()
unpend r = modify $ \s -> s { pending = IS.delete (idx r) (pending s) }

-- | A view of the current heap, with pending cells opaque
viewer :: Abstract (Ptr -> V)
viewer = view <$> gets pending <*> liftEval (gets heap)

-- * Building

-- | Allocate a term on the heap
build :: Term -> Abstract Ptr
build (TPtr q)   = return q
build (TComb c)  = liftEval (asks (prim c . snd))
build (TApp x y) = do
    x' <- build x
    y' <- build y
    liftEval (new_app x' y')

-- | Write a term into a reserved cell.
fill :: Ptr -> Term -> Abstract ()
fill r (TApp x y) = do
    x' <- build x
    y' <- build y
    liftEval (update r (App x' y'))
fill r t = build t >>= liftEval . update r . Ind

idx :: Ptr -> Int
idx (Ptr i) = i
