module MicroPE.Eval where

import Control.Monad.Reader
import Control.Monad.State
import Data.Bits (complement, shiftL, shiftR, (.&.), (.|.), xor)
import Data.Char (chr, ord)
import qualified Data.ByteString as BS
import qualified Data.IntSet as IS
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified System.IO as IO

import MicroPE.Heap.Ptr
import MicroPE.ArrayHeap.Ptr
import MicroPE.Heap
import MicroPE.Node
import MicroPE.Options (optLeaveFromUTF8)
import MicroPE.Runtime.Program
import MicroPE.Runtime.Machine
import MicroPE.Runtime.Stats (recordDispatch, recordRewrite)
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
    | Primitive Ptr Action -- ^ Original action and its view
    | Blocked Ptr   -- ^ The root of an action

-- | Actions that the executor needs to consider (either for execution or
-- for clever residualisation)
-- NOTE: These are all in some sense effectful operations that should be considered
-- as IO operations. They are handled by execIO, effectively, and not in evali, the
-- evaluator.
data Action
    = ArrayAction ArrayAction
    | ForeignAction ForeignCall [Ptr]
    | UnknownAction

-- | Foreign calls _invoked by the prelude_. We cannot in advance know what foreign
-- calls a user might use in their program, but perhaps we can find some middle
-- ground by supporting those that exists in the prelude.
data ForeignCall
    = Putb -- ^ Put a character on a handle

-- | Supported foreign symbols and their arities.
foreignCall :: String -> Maybe (Int, ForeignCall)
foreignCall "putb" = Just (2, Putb)
foreignCall _      = Nothing

-- | Actions that can be performed on arrays.
-- NOTE: The first Ptr to every constructor is a pointer to the array. Once it has
-- been reduced, an ArrayPtr is returned.
data ArrayAction
    = Alloc Ptr Ptr     -- ^ Allocate an array, first ptr = length, second = initial element
    | Copy Ptr          -- ^ Copy an array
    | Size Ptr          -- ^ Compute the size of an array
    | Read Ptr Ptr      -- ^ Read an element off an array. The first ptr is
                        -- a pointer to the array, whereas the second computes
                        -- an int, the index at which to read the array.
    | Write Ptr Ptr Ptr -- ^ Write a value to an array. First ptr is the array, second is the index
                        -- and the last is a ptr to the new value to write to the cell.

-- | Top-level IO executor.
execIO :: Mode -> Ptr -> Eval Outcome
execIO mode action = execIOCPS mode action return

-- | Execute an action with an explicit continuation for its outcome.
execIOCPS :: Mode -> Ptr -> (Outcome -> Eval Outcome) -> Eval Outcome
execIOCPS mode action continue = do
    aView <- exposeAction mode action
    case aView of
        Return v      -> continue (Returned v)
        Blocked m     -> continue (Residual m)
        Primitive m a -> execute mode m a >>= continue

        Bind m k ->
            execIOCPS mode m $ \result -> case result of
                Returned v -> do
                    next <- new_app k v
                    execIOCPS mode next continue
                Residual r -> do
                    k' <- specialiseCont k
                    bound <- mkBind r k'
                    continue (Residual bound)

        Then m n ->
            execIOCPS mode m $ \result -> case result of
                Returned _ -> execIOCPS mode n continue
                Residual r -> do
                    n' <- specialiseAction n
                    sequenced <- mkThen r n'
                    continue (Residual sequenced)

-- | Actually look at an action and, depending on the mode, either execute it
-- or partially evaluate it, yielding residual code.
execute :: Mode -> Ptr -> Action -> Eval Outcome
execute mode p (ArrayAction a)        = executeArray mode p a
execute mode p (ForeignAction f args) = executeForeign mode p f args
execute Specialise _ UnknownAction    = error "specialisation of unknown primitive actions is not implemented"
execute Run _ UnknownAction           = error "unsupported or malformed IO action"

-- | Execute a foreign call
executeForeign :: Mode -> Ptr -> ForeignCall -> [Ptr] -> Eval Outcome
executeForeign Specialise p _ args = do
    mapM_ (evali Specialise) args
    return $ Residual p
executeForeign Run _ Putb [byte, handle] = do
    value <- evalInt Run byte
    stream <- standardHandle Run handle
    case (value, stream) of
        (Just c, Just h) -> do
            liftIO $ IO.hPutChar h (chr c)
            Returned . combUnit <$> asks snd
        _ -> error "putb got stuck during execution"
executeForeign Run _ _ _ = error "invalid arguments to foreign call"

-- | Resolve the standard streams supported by the evaluator.
standardHandle :: Mode -> Ptr -> Eval (Maybe IO.Handle)
standardHandle mode p = do
    result <- evali mode p
    case result of
        Stuck -> return Nothing
        WHNF q -> do
            node <- gets (MicroPE.Heap.lookup q . heap)
            case node of
                Lit (LPrim "IO.stdout") -> return $ Just IO.stdout
                Lit (LPrim "IO.stderr") -> return $ Just IO.stderr
                _ -> case mode of
                    Specialise -> return Nothing
                    Run -> error "unsupported foreign handle"

-- | Execute an array action, retaining its original pointer if blocked.
executeArray :: Mode -> Ptr -> ArrayAction -> Eval Outcome
executeArray Specialise p action = do
    mapM_ (evali Specialise) (arrayArguments action)
    return $ Residual p
executeArray Run p action =
    case action of
        Alloc len initial -> do
            n <- evalInt Run len
            case n of
                Nothing -> return $ Residual p
                Just n' -> Returned <$> allocArray n' initial

        Copy array -> do
            a <- evalArray Run array
            case a of
                Nothing -> return $ Residual p
                Just a' -> Returned <$> copyArray a'

        Size array -> do
            a <- evalArray Run array
            case a of
                Nothing -> return $ Residual p
                Just a' -> Returned <$> (arraySize a' >>= mk_int)

        Read array index -> do
            ix <- evalInt Run index
            case ix of
                Nothing -> return $ Residual p
                Just ix' -> do
                    a <- evalArray Run array
                    case a of
                        Nothing -> return $ Residual p
                        Just a' -> Returned <$> readArray a' ix'

        Write array index value -> do
            ix <- evalInt Run index
            case ix of
                Nothing -> return $ Residual p
                Just ix' -> do
                    a <- evalArray Run array
                    case a of
                        Nothing -> return $ Residual p
                        Just a' -> do
                            writeArray a' ix' value
                            Returned . combUnit <$> asks snd

-- | Argument pointers in the order they are specialised.
arrayArguments :: ArrayAction -> [Ptr]
arrayArguments action = case action of
    Alloc len initial     -> [len, initial]
    Copy array            -> [array]
    Size array            -> [array]
    Read array index      -> [index, array]
    Write array index val -> [index, array, val]

-- | Call the pure reducer, evali, until it encounters an action (or gets stuck)
exposeAction :: Mode -> Ptr -> Eval IOView
exposeAction mode root = do
    hr <- evali mode root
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
    v                         -> Primitive p (actionView v)

-- | Classify a primitive action without evaluating its arguments.
actionView :: V -> Action
actionView v = case v of
    Foreign name :@ byte :@ handle
        | Just (2, f) <- foreignCall name -> ForeignAction f [vPtr byte, vPtr handle]
    Cmb "A.alloc" :@ len :@ initial -> ArrayAction (Alloc (vPtr len) (vPtr initial))
    Cmb "A.copy"  :@ array -> ArrayAction (Copy (vPtr array))
    Cmb "A.size"  :@ array -> ArrayAction (Size (vPtr array))
    Cmb "A.read"  :@ array :@ index -> ArrayAction (Read (vPtr array) (vPtr index))
    Cmb "A.write" :@ array :@ index :@ value ->
        ArrayAction (Write (vPtr array) (vPtr index) (vPtr value))
    _ -> UnknownAction

-- | Given a pointer to the root of an action, specialise the action
specialiseAction :: Ptr -> Eval Ptr
specialiseAction m = do
    result <- execIO Specialise m
    case result of
        Returned v -> mkReturn v
        Residual r -> return r

-- | Given a pointer to a 1-ary IO-monad continuation, apply our trick to it
specialiseCont :: Ptr -> Eval Ptr
specialiseCont k = specialiseIO k 1

-- | Specialise a graph by applying and abstracting over fresh arguments.
specialise :: Ptr -> Int -> Eval Ptr
specialise = specialiseWith $ \body -> do
    _ <- evali Specialise body
    return body

-- | Specialise a graph whose result is an IO action.
specialiseIO :: Ptr -> Int -> Eval Ptr
specialiseIO = specialiseWith specialiseAction

specialiseWith :: (Ptr -> Eval Ptr) -> Ptr -> Int -> Eval Ptr
specialiseWith reduceBody root n
    | n < 0 = error "specialise: negative arity"
    | otherwise = do
        dummies <- replicateM n freshDummy
        body <- foldM new_app root (map snd dummies)
        residual <- reduceBody body
        foldM (flip abstract) residual (reverse (map fst dummies))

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

evali :: Mode -> Ptr -> Eval HeadResult
evali mode root = do
    modify $ \m -> m { frames = [] : frames m }
    result <- reduce mode root
    modify $ \m -> m { frames = tail (frames m) }
    return result

-- | Reduce a graph using the current frame as the application spine.
reduce :: Mode -> Ptr -> Eval HeadResult
reduce mode p = do
    collectStats recordDispatch
    node <- gets (MicroPE.Heap.lookup p . heap)
    case node of
        Ind q -> reduce mode q
        App f _ -> do
            push p
            reduce mode f
        Lit (LPrim name) ->
            -- is the primitive an operation that the reducer should perform?
            case operation mode name of
                Just op -> apply mode p name op
                -- the reducer should not perform an operation, so instead inspect
                -- whether it is an action that the executor should execute.
                Nothing
                    | name `elem` ["IO.stdout", "IO.stderr"] -> reduceValue p node
                    | name `elem` actionHeads -> do
                        spine <- currentFrame
                        return $ WHNF (outermost (p : spine))
                    | otherwise -> error $ "unsupported primitive: " <> name
        Lit (LForImp name) -> case foreignCall name of
            Just _ -> do
                spine <- currentFrame
                return $ WHNF (outermost (p : spine))
            Nothing -> error $ "unsupported foreign call: " <> name
        Dummy _ -> return Stuck
        _ -> reduceValue p node

-- | Return a value in WHNF, or report an invalid application.
reduceValue :: Ptr -> Node -> Eval HeadResult
reduceValue p node = do
    spine <- currentFrame
    if null spine
        then return $ WHNF p
        else do
            nodes <- mapM (\q -> (,) q <$> gets (MicroPE.Heap.lookup q . heap)) spine
            error $ "applied non-function " <> show p <> ": " <> show node
                 <> "; spine: " <> show nodes

-- | Primitives whose applications represent IO actions.
actionHeads :: [String]
actionHeads = [ "IO.return"
              , "IO.>>="
              , "IO.>>"
              , "A.alloc"
              , "A.copy"
              , "A.size"
              , "A.read"
              , "A.write"
              ]

-- | A rewrite rule that handling a primitive combinator should implement
type Rewrite = Ptr -> [Ptr] -> Eval ()

-- | Result of reducing a primitive
data PrimitiveResult
    = Computed Ptr     -- ^ A result was computed
    | PrimitiveBlocked -- ^ Reduction was blocked due to dynamic information

-- | A primitive-evaluator takes a spine, and returns a PrimitiveResult
type Primitive = [Ptr] -> Eval PrimitiveResult

-- | Operations to perform
data Operation
    = Combinator Int Rewrite -- ^ A combinator to reduce, the arity and the rewrite to apply
    | Scalar Int Primitive   -- ^ A primitive to reduce, its arity and the primitive handler
    | PerformIO              -- ^ Special case for performIO. By making it an Operation here,
                             -- I implement its behaviour at a place where I can still reach the
                             -- redex it came from.

-- | Return the arity of an operation
arity :: Operation -> Int
arity (Combinator n _) = n
arity (Scalar n _)     = n
arity PerformIO        = 1

-- | Consume a saturated redex, or return the partial application.
apply :: Mode -> Ptr -> String -> Operation -> Eval HeadResult
apply mode headPtr name op = do
    spine <- currentFrame
    case splitAt (arity op) spine of
        (apps, rest)
            | length apps == arity op -> do
                args <- mapM arg apps
                let redex = last apps
                case op of
                    Combinator _ rewrite -> do
                        rewrite redex args
                        collectStats (recordRewrite name)
                        putFrame rest
                        reduce mode redex
                    Scalar _ primitive -> do
                        result <- primitive args
                        case result of
                            PrimitiveBlocked -> return Stuck
                            Computed p -> do
                                collectStats (recordRewrite name)
                                setind redex p
                                putFrame rest
                                reduce mode redex
                    PerformIO -> do
                        result <- execIO mode (head args)
                        case result of
                            Returned p -> do
                                collectStats (recordRewrite name)
                                setind redex p
                                putFrame rest
                                reduce mode redex
                            Residual r -> case mode of
                                Specialise -> do
                                    setarg redex r
                                    return Stuck
                                Run -> error "IO.performIO got stuck during execution"
        _ -> return $ WHNF (outermost (headPtr:spine))

-- | Given the name of a primitive combinator, return the Operation
operation :: Mode -> String -> Maybe Operation
operation _ "IO.performIO" = Just PerformIO
operation mode name = case combinator name of
    Just (n, rewrite) -> Just (Combinator n rewrite)
    Nothing -> scalarPrimitive mode name

-- | A Decoder takes a pointer to a graph and _might_ return a value.
-- If Nothing is returned, the a could not be computed due to reliance od
-- dynamic information.
-- A Decoder will evaluate the graph at the Ptr, and retrieve the a underneath.
type Decoder a = Ptr -> Eval (Maybe a)

-- | Given a value, encode it into the graph. Always succeeds.
type Encoder a = a -> Eval Ptr

-- | Unary primitives
unary :: Decoder a -> Encoder b -> (a -> b) -> Primitive
unary decode encode f [x] = do
    mx <- decode x
    case mx of
        Nothing -> return PrimitiveBlocked
        Just x' -> Computed <$> encode (f x')
unary _ _ _ _ = error "invalid arguments to unary primitive"

-- | Binary primitives
binaryRightFirst :: Decoder a -> Encoder b -> (a -> a -> b) -> Primitive
binaryRightFirst decode encode f [x, y] = do
    my <- decode y
    case my of
        Nothing -> return PrimitiveBlocked
        Just y' -> do
            mx <- decode x
            case mx of
                Nothing -> return PrimitiveBlocked
                Just x' -> Computed <$> encode (f x' y')
binaryRightFirst _ _ _ _ = error "invalid arguments to binary primitive"

-- | Evaluate the first argument of seq, retaining the application if blocked.
seqPrimitive :: Mode -> Primitive
seqPrimitive mode [x, y] = do
    result <- evali mode x
    case result of
        WHNF _ -> return $ Computed y
        Stuck  -> return PrimitiveBlocked
seqPrimitive _ _ = error "invalid arguments to seq"

-- | Convert a supported standard foreign pointer to a pointer.
foreignPtr :: Mode -> Primitive
foreignPtr mode [p] = do
    result <- standardHandle mode p
    case result of
        Just _  -> return $ Computed p
        Nothing -> return PrimitiveBlocked
foreignPtr _ _ = error "invalid arguments to fp2p"

-- | Optionally retain fromUTF8 while specialising its argument to WHNF.
fromUTF8Primitive :: Mode -> Primitive
fromUTF8Primitive mode args = do
    leave <- asks (optLeaveFromUTF8 . fst)
    case (mode, leave, args) of
        (Specialise, True, [x]) -> do
            _ <- evali Specialise x
            return PrimitiveBlocked
        _ -> unary (evalUTF8 mode) encodeString id args

-- ** Decoders

-- | Decode an Int
evalInt :: Mode -> Decoder Int
evalInt mode p = do
    result <- evali mode p
    case result of
        Stuck -> return Nothing
        WHNF q -> do
            node <- gets (MicroPE.Heap.lookup q . heap)
            case node of
                Lit (LInt n) -> return (Just n)
                _ -> error "expected an integer"

-- | Decode an array identifier.
evalArray :: Mode -> Decoder ArrayPtr
evalArray mode p = do
    result <- evali mode p
    case result of
        Stuck -> return Nothing
        WHNF q -> do
            node <- gets (MicroPE.Heap.lookup q . heap)
            case node of
                Array i -> return (Just i)
                _ -> error "expected an array"

-- | Decode a Double
evalDouble :: Mode -> Decoder Double
evalDouble mode p = do
    result <- evali mode p
    case result of
        Stuck -> return Nothing
        WHNF q -> do
            node <- gets (MicroPE.Heap.lookup q . heap)
            case node of
                Lit (LDouble n) -> return (Just n)
                _ -> error "expected a double"

-- | Decode a UTF-8 byte string.
evalUTF8 :: Mode -> Decoder String
evalUTF8 mode p = do
    result <- evali mode p
    case result of
        Stuck -> return Nothing
        WHNF q -> do
            node <- gets (MicroPE.Heap.lookup q . heap)
            case node of
                Lit (LUStr bytes) ->
                    case TE.decodeUtf8' (BS.pack (map (fromIntegral . ord) bytes)) of
                        Right str -> return $ Just (T.unpack str)
                        Left err  -> error $ "invalid UTF-8: " <> show err
                _ -> error "fromUTF8: expected a byte string"

-- ** Encoders

-- | Encode a double
encodeDouble :: Encoder Double
encodeDouble = MicroPE.Runtime.Machine.alloc . Lit . LDouble

-- | Encode a string as a list of character code points.
encodeString :: Encoder String
encodeString str = do
    consts <- asks snd
    let nil = prim "K" consts
        cons = prim "O" consts
    foldM (addChar cons) nil (reverse str)
  where
    addChar cons tailPtr c = do
        charPtr <- mk_int (ord c)
        headPtr <- new_app cons charPtr
        new_app headPtr tailPtr

-- | Encode a Bool, by referring to constant allocated A or K
encodeBool :: Encoder Bool
encodeBool b = do
    consts <- asks snd
    return $ if b then combTrue consts else combFalse consts

-- | Encode an Ordering, by referring to constant allocated LT, EQ, GT
encodeOrdering :: Encoder Ordering
encodeOrdering ordering = do
    consts <- asks snd
    return $ case ordering of
        LT -> combLT consts
        EQ -> combEQ consts
        GT -> combGT consts

-- ** Scalar Primitive map

scalarPrimitive :: Mode -> String -> Maybe Operation
scalarPrimitive mode name = case name of
    "seq"  -> Just $ Scalar 2 $ seqPrimitive mode
    "fp2p" -> Just $ Scalar 1 $ foreignPtr mode
    "fromUTF8" -> Just $ Scalar 1 $ fromUTF8Primitive mode
    "+"    -> binaryInt (+)
    "-"    -> binaryInt (-)
    "*"    -> binaryInt (*)
    "quot" -> binaryInt quot
    "rem"  -> binaryInt rem
    "subtract" -> binaryInt (flip (-))
    "uquot" -> binaryWord quot
    "urem" -> binaryWord rem
    "neg"  -> unaryInt negate
    "and"  -> binaryInt (.&.)
    "or"   -> binaryInt (.|.)
    "xor"  -> binaryInt xor
    "inv"  -> unaryInt complement
    "shl"  -> binaryInt shiftL
    "shr"  -> binaryInt (\x n -> fromIntegral ((fromIntegral x :: Word) `shiftR` n))
    "ashr" -> binaryInt shiftR
    "=="   -> compareInt (==)
    "/="   -> compareInt (/=)
    "<"    -> compareInt (<)
    "<="   -> compareInt (<=)
    ">"    -> compareInt (>)
    ">="   -> compareInt (>=)
    "icmp" -> orderingInt compare
    "u<"   -> compareWord (<)
    "u<="  -> compareWord (<=)
    "u>"   -> compareWord (>)
    "u>="  -> compareWord (>=)
    "ucmp" -> orderingWord compare
    "f+"   -> binaryDouble (+)
    "f-"   -> binaryDouble (-)
    "f*"   -> binaryDouble (*)
    "f/"   -> binaryDouble (/)
    "fneg" -> unaryDouble negate
    "f=="  -> compareDouble (==)
    "f/="  -> compareDouble (/=)
    "f<"   -> compareDouble (<)
    "f<="  -> compareDouble (<=)
    "f>"   -> compareDouble (>)
    "f>="  -> compareDouble (>=)
    "itof" -> Just $ Scalar 1 $ unary (evalInt mode) encodeDouble fromIntegral
    _      -> Nothing
  where
    unaryInt f      = Just $ Scalar 1 $ unary (evalInt mode) mk_int f
    binaryInt f     = Just $ Scalar 2 $ binaryRightFirst (evalInt mode) mk_int f
    binaryWord f    = binaryInt (\x y -> fromIntegral (f (fromIntegral x :: Word) (fromIntegral y :: Word)))
    compareInt f    = Just $ Scalar 2 $ binaryRightFirst (evalInt mode) encodeBool f
    orderingInt f   = Just $ Scalar 2 $ binaryRightFirst (evalInt mode) encodeOrdering f
    compareWord f   = compareInt (\x y -> f (fromIntegral x :: Word) (fromIntegral y :: Word))
    orderingWord f  = orderingInt (\x y -> f (fromIntegral x :: Word) (fromIntegral y :: Word))
    unaryDouble f   = Just $ Scalar 1 $ unary (evalDouble mode) encodeDouble f
    binaryDouble f  = Just $ Scalar 2 $ binaryRightFirst (evalDouble mode) encodeDouble f
    compareDouble f = Just $ Scalar 2 $ binaryRightFirst (evalDouble mode) encodeBool f

-- ** Combinator Primitive map

-- | A mapping of a combinator to a tuple of its arity and rewrite handlers
combinator :: String -> Maybe (Int, Rewrite)
combinator name = case name of
    "I"   -> Just (1, rewriteI)
    "chr" -> Just (1, rewriteI)
    "ord" -> Just (1, rewriteI)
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
