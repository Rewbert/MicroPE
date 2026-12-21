-- | This module only has one purpose, to produce strings from the result types
-- defined by the REPL execute module.
module REPL.Present (renderResult, renderError) where

import qualified Data.Map.Strict as M
import qualified Data.Text.Lazy as T
import qualified MicroPE.Eval as E
import MicroPE.Runtime.Stats (Stats(..))
import MicroPE.Runtime.Trace (TraceEntry(..))
import REPL.Commands
import REPL.Execute

renderReference :: Reference -> String
renderReference (ByName name) = name
renderReference (ByCell ptr) = show ptr
renderReference ProgramRoot = "@root"
renderReference LastResult = "@result"

renderResult :: Result -> String
renderResult (Rendered expression) = expression
renderResult (CellContents ptr node) = show ptr ++ " -> " ++ show node
renderResult (GraphSize ref n) = "size of " ++ renderReference ref ++ ": " ++ show n ++ " cells"
renderResult Collected = "garbage collection complete"
renderResult (Dumped file) = "wrote graph to " ++ file
renderResult (Executed (E.Returned p)) = "returned value: " ++ show p ++ " (@result)"
renderResult (Executed (E.Residual p)) = "residual action: " ++ show p ++ " (@result)"
renderResult (Specialised p) = "specialised graph: " ++ show p ++ " (@result)"
renderResult (StatisticsResult s) = unlines $
    ["dispatches: " ++ show (dispatches s), "rewrites:"] ++
    ["  " ++ name ++ ": " ++ show n | (name, n) <- M.toAscList (rewrites s)]
renderResult NoStatistics = "no command statistics available"
renderResult StatisticsDisabled = "statistics collection is disabled"
renderResult (Updated ptr node) = show ptr ++ " -> " ++ show node
renderResult (DotRendered contents) = T.unpack contents
renderResult (DotWritten file) = "wrote graph to " ++ file
renderResult (TraceResult entries) = unlines (map renderEntry entries)
  where
    renderEntry :: TraceEntry -> String
    renderEntry (TraceEntry ptr node args) = show ptr ++ " -> " ++ show node ++ " (spine arguments " ++ show args ++ ")"
renderResult (TraceStarted n) = "tracing enabled (last " ++ show n ++ " visits)"
renderResult TraceStopped = "tracing disabled"

renderError :: CommandError -> String
renderError (Unresolved ref) = "cannot resolve reference: " ++ renderReference ref
renderError (RenderFailed err) = "cannot render graph: " ++ err
renderError (DumpFailed err) = "cannot dump graph: " ++ err
renderError (NotApplication ref) = "not an application: " ++ renderReference ref
renderError (DotFailed err) = "cannot produce DOT graph: " ++ err
