module MicroPE.Load.Parse where

import Control.Monad.Reader
import Control.Monad.State

import qualified Data.IntMap as IM

import MicroPE.Options
import MicroPE.Heap.Ptr
import MicroPE.Node
import MicroPE.Runtime.Machine
import MicroPE.Runtime.Program
import MicroPE.Load.Lex

-- | Top-level parser entry-point
parseComb :: String -> (Options, Known) -> Machine -> IO (CombVersion, Ptr, Machine, IM.IntMap Ptr)
parseComb inp rdst m =
    let (version, rest) = checkHeader inp
    in case lexComb rest of
        Left err -> error err
        Right ts -> do
            ((ptr, nameMap), machine) <- runEval (evalParser (parseTokens ts)) rdst m
            return (version, ptr, machine, nameMap)

-- | Ensure that the combinator format is of the correct version
checkHeader :: String -> (CombVersion, String)
checkHeader ('z':_) = error "compressed combinator files are not supported"
checkHeader ('Z':_) = error "compressed combinator files are not supported"
checkHeader inp = case lexHeader inp of
    Left err -> error err
    Right ((version, _numLabels), rest) ->
        if version == "v7.2"
            then (V72, rest)
            else error $ "unsupported combinator format version - expected: "
                       <> "v7.2 found: " <> version

-- | State used during parsing
data ParserState = ParserState
  { parsed :: [Ptr]         -- ^ Stack of parsed graphs
  , labels :: IM.IntMap Ptr -- ^ Cells in which labels have been allocated
  }

-- | A fresh parser state
emptyParserState :: ParserState
emptyParserState = ParserState { parsed = []
                               , labels = IM.empty
                               }

-- | A parser type, that maps identifiers from the combinator file to
-- the cells in which they've been allocated. It adds a parser state to the
-- underlying monad that the partial evaluator uses, and populates the heap via
-- ordinary alloc calls, etc.
type Parse = StateT ParserState Eval

-- | Run the parser, yielding the underlying Eval computation
evalParser :: Parse a -> Eval (a, IM.IntMap Ptr)
evalParser prs = fmap labels <$> runStateT prs emptyParserState

-- | Push a pointer on to the stack
push :: Ptr -> Parse ()
push p = modify $ \st -> st { parsed = p : parsed st }

-- | Pop a pointer off of the stack
pop :: Parse Ptr
pop = do
    st <- get
    case parsed st of
        [] -> error "stack empty during parsing"
        (p:ptrs) -> do
            put $ st { parsed = ptrs }
            return p

-- | Return the top of the stack without removing it
top :: Parse Ptr
top = do
    st <- get
    case parsed st of
        [] -> error "stack empty during parsing"
        (p:_) -> return p

-- | This is called when a label is referenced. We might reference a label before
-- it has been defined, in which case we allcate a dummy node (which we will
-- eventually overwrite).
findLabel :: Int -> Parse Ptr
findLabel i = do
    st <- get
    case IM.lookup i (labels st) of
        Just p  -> return p
        Nothing -> do
            p <- lift $ alloc (Ind (error "this will not be evaluated"))
            put $ st { labels = IM.insert i p (labels st) }
            return p

-- | This is called when a label is defined. A label might already have been
-- referenced, in which case there is a cell already allocated. We overwrite the
-- previously allocated dummy node with an indirection to the graph.
defineLabel :: Int -> Ptr -> Parse ()
defineLabel i p = do
    st <- get
    case IM.lookup i (labels st) of
        Just fwd -> lift $ update fwd (Ind p)
        Nothing  -> put $ st { labels = IM.insert i p (labels st) }

-- | Actually parse the tokens and build the graph. The only two tricky cases are
-- TDef and TRef.
parseTokens :: [Token] -> Parse Ptr
parseTokens []     = error "unexpected end up input, missing }"
parseTokens (t:ts) = case t of
    TApp   -> do
        a <- pop
        f <- pop
        ptr <- lift $ new_app f a
        push ptr
        parseTokens ts
    TDef i -> do
        p <- top
        defineLabel i p
        parseTokens ts
    TRef i -> do
        p <- findLabel i
        push p
        parseTokens ts
    TLit (LInt i) -> do
        p <- lift $ mk_int i
        push p
        parseTokens ts
    TLit (LPrim p) -> do
        k <- lift $ asks snd
        let n = prim p k
        n `seq` push n
        parseTokens ts
    TLit l -> do
        p <- lift $ alloc (Lit l)
        push p
        parseTokens ts
    TEnd   -> return =<< pop
