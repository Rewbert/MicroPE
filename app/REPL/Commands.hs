module REPL.Commands where

import Control.Monad.State

import qualified Data.IntSet as IS
import qualified Data.Map as M

import REPL.Monad

import MicroPE.Heap.Ptr
import MicroPE.Heap
import MicroPE.Runtime.Machine
import MicroPE.GC

-- | Referencing a graph
data Reference
    = ByName String -- ^ Referenced by its definition name
    | ByCell Ptr    -- ^ A direct reference to a cell
    deriving Show

-- | Resolve a Reference to a Ptr. If the reference is a direct Ptr, it checks
-- whether it is allocated or not. Named definitions are assumed to always survive
-- GC and remain allocated, so no check is performed there.
resolveReference :: Reference -> REPL (Maybe Ptr)
resolveReference (ByCell ptr) = do
    h <- lift $ gets heap
    if isAllocated ptr h
        then return $ Just ptr
        else return Nothing
resolveReference (ByName ref) = do
    ns <- gets definitions
    return $ M.lookup ref ns

-- | Top-level command type, collecting all types of commands
data Command
    = View ViewCommand           -- ^ Commands to view or render different parts of the session
    | Aggregate AggregateCommand -- ^ Commands that computes some aggregate of the graph
    | GC                         -- ^ Run the garbage collector
    deriving Show

-- | Commands that are read-only, to view different parts of the graph (or
-- REPL state, such as the definition map).
data ViewCommand
    = Names NameSelection -- ^ View the definition names and cell locations of
                          -- the program.
    | Cell Reference      -- ^ View the contents of a cell
    | Tree Reference Int  -- ^ Render the graph of the given location, up the a
                          -- given depth.
    deriving Show

-- | Select which names to render
data NameSelection
    = AllNames  -- ^ Render the name and cell of every definition
    | UserNames -- ^ Render the name and cell of only those definitions that the
                -- user have written, meaning that we exclude Prelude definitions.
    deriving Show
-- | Commands that computes some aggregate of the graph, such as the size of the
-- program, number of cells like Y, etc, etc.
data AggregateCommand
    = Size Reference SizeMode -- ^ How many cells (excluding indirections) are
                              -- reachable from the given reference?
    deriving Show

-- | How to render size data
data SizeMode
    = Compact -- ^ Only the reachable cells from the root, minus indirectinos
    | Total   -- ^ All allocated cells
    deriving Show

data REPLOutput
    = OSize Reference SizeMode Int
    | Unresolved Reference
    | Literal String
    deriving Show

showREPLOutput :: REPLOutput -> String
showREPLOutput (OSize ref Compact i) = "size of graph reachable from " <> showReference ref <> ": " <> show i
showREPLOutput (OSize ref Total i)   = "size of heap: " <> show i
showREPLOutput (Unresolved (ByName ref)) = "definition " <> ref <> " cannot be resolved"
showREPLOutput (Unresolved (ByCell ptr)) = "cell " <> show ptr <> " is not allocated"
showREPLOutput (Literal str) = str

showReference :: Reference -> String
showReference (ByName ref) = ref
showReference (ByCell ptr) = show ptr

-- * Command parsing

data ParseError = ParseError deriving Show

-- | Placeholder, will be replaced by an actual parser
parseCommand :: String -> Either ParseError Command
parseCommand "gc" = Right GC
parseCommand ('s':'i':'z':'e':' ':mode:' ':name) = Right $ Aggregate $ Size (ByName name) (if mode == 'c' then Compact else if mode == 't' then Total else error "not an OK mode")
parseCommand cmd = Left ParseError -- not implemented yet

-- * Command handling

handleCommand :: Command -> REPL [REPLOutput]
handleCommand (Aggregate ac) = handleAggregateCommand ac
handleCommand GC             = handleGC
handleCommand c = undefined

handleAggregateCommand :: AggregateCommand -> REPL [REPLOutput]
handleAggregateCommand (Size ref Compact) = do
    h <- lift $ gets heap
    mptr <- resolveReference ref
    case mptr of
        Just ptr -> do let size = IS.size $ live [ptr] h
                       return [OSize ref Compact size]
        Nothing -> return [Unresolved ref]
handleAggregateCommand (Size ref Total) = do
    h <- lift $ gets heap
    return [OSize ref Total (size h)]

handleGC :: REPL [REPLOutput]
handleGC = do
    rs <- replRoots <$> get
    lift $ gcWithAdditionalRoots rs
    return $ [Literal "performed garbage collection"]