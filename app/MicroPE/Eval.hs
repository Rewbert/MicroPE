module MicroPE.Eval where

import Control.Monad.Reader
import Control.Monad.State
import qualified Data.IntSet as IS

import MicroPE.Heap.Ptr
import MicroPE.Heap
import MicroPE.Runtime.Program
import MicroPE.Runtime.Machine
import MicroPE.Abstract.View
import MicroPE.Abstract

-- * ExecIO

-- | What mode should the evaluator run in?
data Mode
    = Run        -- ^ Perform effects (only meaningful for some effects)
    | Specialise -- ^ Produce residual code

data Outcome
    = Returned Ptr -- ^ v      :: a
    | Residual Ptr -- ^ action :: IO a

-- | View of the 'head' of an IO action
-- This is produced by inspecting the graph after calling evali
data IOView
    = Return Ptr    -- ^ IO.return
    | Bind Ptr Ptr  -- ^ IO.>>=
    | Then Ptr Ptr  -- ^ IO.>>
    | Primitive Ptr -- ^ An action to perform (or residualise)
    | Blocked Ptr   -- ^ The root of an action

-- | Top-level IO executor.
execIO :: Mode -> Ptr -> Eval Outcome
execIO mode action = do
    aView <- exposeAction action
    case aView of
        Return v    -> return $ Returned v
        Blocked m   -> return $ Residual m
        Primitive m -> execute mode m

        Bind m k -> do
            result <- execIO mode m
            case result of
                Returned v -> new_app k v >>= execIO mode
                Residual r -> do
                    k' <- specialiseCont k
                    Residual <$> mkBind r k'

        Then m n -> do
            result <- execIO mode m
            case result of
                Returned _ -> execIO mode n
                Residual r -> do
                    n' <- specialiseAction n
                    Residual <$> mkThen r n'

-- | Actually look at an action and, depending on the mode, either execute it
-- or partially evaluate it, yielding residual code.
execute :: Mode -> Ptr -> Eval Outcome
execute m p = error "<not implemented yet>"

-- | Call the pure reducer, evali, until it encounters an action (or gets stuck)
exposeAction :: Ptr -> Eval IOView
exposeAction root = do
    hr <- evali root
    case hr of
        Stuck -> return $ Blocked root
        WHNF p -> gets (flip ioView p . heap)

-- | Use the view machinery from the Abstraction module to create a view of the
-- heap, matching on the interesting cases.
ioView :: Heap -> Ptr -> IOView
ioView h p = case view IS.empty h p of
    Cmb "IO.return" :@ x      -> Return (vPtr x)
    Cmb "IO.>>="    :@ m :@ k -> Bind (vPtr m) (vPtr k)
    Cmb "IO.>>"     :@ m :@ n -> Then (vPtr m) (vPtr n)
    _                         -> Primitive p

-- | Given a pointer to the root of an action, specialise the action
specialiseAction :: Ptr -> Eval Ptr
specialiseAction m = do
    result <- execIO Specialise m
    case result of
        Returned v -> mkReturn v
        Residual r -> return r

-- | Given a pointer to a 1-ary IO-monad continuation, apply our trick to it
specialiseCont :: Ptr -> Eval Ptr
specialiseCont k = do
    (name, d) <- freshDummy
    body      <- new_app k d
    residual  <- specialiseAction body
    abstract name residual

-- | Build "IO.return @ v"
mkReturn :: Ptr -> Eval Ptr
mkReturn v = do
    k <- asks snd
    new_app (prim "IO.return" k) v

-- | Build "IO.>>= m k"
mkBind :: Ptr -> Ptr -> Eval Ptr
mkBind m k = do
    kn <- asks snd
    e1 <- new_app (prim "IO.>>=" kn) m
    new_app e1 k

-- | Build "IO.>> m n"
mkThen :: Ptr -> Ptr -> Eval Ptr
mkThen m n = do
    k <- asks snd
    e1 <- new_app (prim "IO.>>" k) m
    new_app e1 n

-- * EvalI

-- | The result of evali
data HeadResult
    = WHNF Ptr -- ^ An actual value
    | Stuck    -- ^ The result of evali depended on something dynamic and could
               -- not be computed. Since evali does in-place updates, the root
               -- of whatever we gave to evali is still a valid pointer to that
               -- graph.

evali :: Ptr -> Eval HeadResult
evali p = undefined