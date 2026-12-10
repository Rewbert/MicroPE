module MicroPE.Eval where

import Control.Monad.Reader
import Control.Monad.State
import qualified Data.IntSet as IS

import MicroPE.Heap.Ptr
import MicroPE.Heap
import MicroPE.Node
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

-- ** Frame management

-- | Return the outermost pointer from the given spine
outermost :: [Ptr] -> Ptr
outermost [] = error "outermost invoked with empty spine - impossible"
outermost xs = last xs

-- | Retrieve the current frame
currentFrame :: Eval [Ptr]
currentFrame = do
    fs <- gets frames
    case fs of
        frame : _ -> return frame
        []        -> error "no evaluator frame"

-- | Replace the current outermost frame with a new one
putFrame :: [Ptr] -> Eval ()
putFrame frame =
    modify $ \m -> case frames m of
        _ : rest -> m { frames = frame : rest }
        []       -> error "no evaluator frame"

-- | Push a new pointer to the outermost frame
push :: Ptr -> Eval ()
push p = do
    frame <- currentFrame
    putFrame (p : frame)

-- ** The reducer

evali :: Ptr -> Eval HeadResult
evali root = do
    modify $ \m -> m { frames = [] : frames m }
    result <- reduce root
    modify $ \m -> m { frames = tail (frames m) }
    return result

-- | Reduce a graph using the current frame as the application spine.
reduce :: Ptr -> Eval HeadResult
reduce p = do
    node <- gets (MicroPE.Heap.lookup p . heap)
    case node of
        Ind q -> reduce q
        App f _ -> do
            push p
            reduce f
        Lit (LPrim name) ->
            case combinator name of
                Just (arity, rewrite) -> apply p arity rewrite
                Nothing -> error $ "unsupported primitive: " <> name
        Dummy _ -> return Stuck
        _ -> do
            spine <- currentFrame
            if null spine
                then return $ WHNF p
                else error "applied a non-function value"

-- | A rewrite rule that handling a primitive combinator should implement
type Rewrite = Ptr -> [Ptr] -> Eval ()

-- | Consume a saturated redex, or return the partial application.
apply :: Ptr -> Int -> Rewrite -> Eval HeadResult
apply headPtr arity rewrite = do
    spine <- currentFrame
    case splitAt arity spine of
        (apps, rest)
            | length apps == arity -> do
                args <- mapM arg apps
                let redex = last apps -- the 'topmost' application node of the
                                      -- current combinator to reduce
                rewrite redex args    -- apply the rule, which overwrites redex
                                      -- with the result
                putFrame rest
                reduce redex -- recurse with the new result
        _ -> return $ WHNF (outermost (headPtr:spine))

-- | A mapping of a combinator to a tuple of its arity and rewrite handlers
combinator :: String -> Maybe (Int, Rewrite)
combinator name = case name of
    "I"   -> Just (1, rewriteI)
    "K"   -> Just (2, rewriteK)
    "S"   -> Just (3, rewriteS)
    "S'"  -> Just (4, rewriteS')
    "B"   -> Just (3, rewriteB)
    "B'"  -> Just (4, rewriteB')
    "C"   -> Just (3, rewriteC)
    "C'"  -> Just (4, rewriteC')
    "Y"   -> Just (1, rewriteY)
    "A"   -> Just (2, rewriteA)
    "U"   -> Just (2, rewriteU)
    "Z"   -> Just (3, rewriteZ)
    "P"   -> Just (3, rewriteP)
    "R"   -> Just (3, rewriteR)
    "O"   -> Just (4, rewriteO)
    "K2"  -> Just (3, rewriteK2)
    "K3"  -> Just (4, rewriteK3)
    "K4"  -> Just (5, rewriteK4)
    "C'B" -> Just (4, rewriteC'B)
    _   -> Nothing

-- | I x -> x
rewriteI :: Rewrite
rewriteI n [x] = setind n x
rewriteI _ _ = error "invalid arguments to I"

-- | K x y -> x
rewriteK :: Rewrite
rewriteK n [x, _] = setind n x
rewriteK _ _ = error "invalid arguments to K"

-- | S x y z -> x z (y z)
rewriteS :: Rewrite
rewriteS n [x, y, z] = do
    xz <- new_app x z
    yz <- new_app y z
    goap n xz yz
rewriteS _ _ = error "invalid arguments to S"

-- | S' x y z w -> x (y w) (z w)
rewriteS' :: Rewrite
rewriteS' n [x, y, z, w] = do
    zw <- new_app z w
    yw <- new_app y w
    xyw <- new_app x yw
    goap n xyw zw
rewriteS' _ _ = error "invalid arguments to S'"

-- | B x y z -> x (y z)
rewriteB :: Rewrite
rewriteB n [x, y, z] = do
    yz <- new_app y z
    goap n x yz
rewriteB _ _ = error "invalid arguments to B"

-- | B' x y z w -> x y (z w)
rewriteB' :: Rewrite
rewriteB' n [x, y, z, w] = do
    zw <- new_app z w
    xy <- new_app x y
    goap n xy zw
rewriteB' _ _ = error "invalid arguments to B'"

-- | C x y z -> x z y
rewriteC :: Rewrite
rewriteC n [x, y, z] = do
    xz <- new_app x z
    goap n xz y
rewriteC _ _ = error "invalid arguments to C"

-- | C' x y z w -> x (y w) z
rewriteC' :: Rewrite
rewriteC' n [x, y, z, w] = do
    yw <- new_app y w
    xyw <- new_app x yw
    goap n xyw z
rewriteC' _ _ = error "invalid arguments to C'"

-- | Y x -> magic
rewriteY :: Rewrite
rewriteY n [x] = goap n x n
rewriteY _ _ = error "invalid arguments to Y"

-- | A x y -> y
rewriteA :: Rewrite
rewriteA n [_, y] = setind n y
rewriteA _ _ = error "invalid arguments to A"

-- | U x y -> y x
rewriteU :: Rewrite
rewriteU n [x, y] = goap n y x
rewriteU _ _ = error "invalid arguments to U"

-- | Z x y z -> x y
rewriteZ :: Rewrite
rewriteZ n [x, y, _] = goap n x y
rewriteZ _ _ = error "invalid arguments to Z"

-- | P x y z -> z x y
rewriteP :: Rewrite
rewriteP n [x, y, z] = do
    zx <- new_app z x
    goap n zx y
rewriteP _ _ = error "invalid arguments to P"

-- | R x y z -> y z x
rewriteR :: Rewrite
rewriteR n [x, y, z] = do
    yz <- new_app y z
    goap n yz x
rewriteR _ _ = error "invalid arguments to R"

-- | O x y z w -> w x y
rewriteO :: Rewrite
rewriteO n [x, y, _, w] = do
    wx <- new_app w x
    goap n wx y
rewriteO _ _ = error "invalid arguments to O"

-- | K2 x y z -> x
rewriteK2 :: Rewrite
rewriteK2 n [x, _, _] = setind n x
rewriteK2 _ _ = error "invalid arguments to K2"

-- | K3 x y z w -> x
rewriteK3 :: Rewrite
rewriteK3 n [x, _, _, _] = setind n x
rewriteK3 _ _ = error "invalid arguments to K3"

-- | K4 x y z w v -> x
rewriteK4 :: Rewrite
rewriteK4 n [x, _, _, _, _] = setind n x
rewriteK4 _ _ = error "invalid arguments to K4"

-- | C'B x y z w -> x z (y w)
rewriteC'B :: Rewrite
rewriteC'B n [x, y, z, w] = do
    xz <- new_app x z
    yw <- new_app y w
    goap n xz yw
rewriteC'B _ _ = error "invalid arguments to C'B"
