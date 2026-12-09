module REPL.Commands where

import REPL.Monad
import MicroPE.Heap.Ptr

-- | Referencing a graph
data Reference
    = ByName String -- ^ Referenced by its definition name
    | ByCell Ptr    -- ^ A direct reference to a cell
    deriving Show

-- | Top-level command type, collecting all types of commands
data Command
    = View ViewCommand -- ^ Commands to view or render different parts of the session
    | GC               -- ^ Run the garbage collector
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

-- * Command parsing

data ParseError = ParseError deriving Show

parseCommand :: String -> Either ParseError Command
parseCommand "gc" = Right GC
parseCommand cmd = Left ParseError -- not implemented yet