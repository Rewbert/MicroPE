module REPL.Commands where

import MicroPE.Eval (Mode)
import MicroPE.Heap.Ptr (Ptr)
import MicroPE.Node (Lit)

-- | How to reference a part of the graph
data Reference
    = ByName String -- ^ Reference it by its definition name
    | ByCell Ptr    -- ^ A direct reference to a cell
    | ProgramRoot   -- ^ The root of the entire program
    | LastResult    -- ^ The last result computed by the REPL
    deriving Show

-- | Commands that the REPL can execute
data Command
    = Execute ExecutableCommand
    | Quit

data ExecutableCommand
    = Query QueryCommand
    | Transform TransformCommand
    | Manage ManageCommand

-- | Commands that query the REPL for information about the loaded graph
data QueryCommand
    = Render Reference        -- ^ Render the reachable combinator expression
    | Cell Reference          -- ^ Inspect the node stored in a cell
    | Fun Reference           -- ^ Inspect the function of an application
    | Arg Reference           -- ^ Inspect the argument of an application
    | Size Reference          -- ^ What is the size of the graph reachable from the reference?
    | Dump Reference FilePath -- ^ Write the reachable graph as a combinator file
    | Dot Reference (Maybe (FilePath, DotFormat)) -- ^ Display DOT or write an image
    | Statistics Bool         -- ^ Statistics after the last command, or its contribution
    | ShowTrace
    deriving Show

data DotFormat = PNG | PDF deriving Show

-- | Commands that transform the graph in some way
data TransformCommand
    = ExecIO Reference Mode -- ^ Call the executor on the graph pointer to by the
                            -- reference, with the given mode.
    | SpecialiseGraph Reference Int -- ^ Given a reference to a pure function, of
                                    -- the given arity, specialise it with that many
                                    -- dummy arguments.
    | SpecialiseIO Reference Int    -- ^ Same as SpecialiseGraph, but where the function
                                    -- is an IO computation.
    | Update Reference UpdateNode -- ^ Update a cell; cycles are not checked

-- | Representation of a node to write to a cell
data UpdateNode
    = UpdateLit Lit                 -- ^ Plain literal
    | UpdateInd Reference           -- ^ Indirection node
    | UpdateApp Reference Reference -- ^ Application node

-- | Commands that perform some kind of management tasks
data ManageCommand
    = GC -- ^ Perform a GC
    | StartTrace Int
    | StopTrace
    deriving Show

