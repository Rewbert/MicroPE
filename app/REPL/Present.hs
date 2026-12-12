-- | This module only has one purpose, to produce strings from the result types
-- defined by the REPL execute module.
module REPL.Present (renderResult, renderError) where

import qualified MicroPE.Eval as E
import REPL.Commands
import REPL.Execute

renderReference :: Reference -> String
renderReference (ByName name) = name
renderReference (ByCell ptr) = show ptr
renderReference ProgramRoot = "@root"
renderReference LastResult = "@result"

renderResult :: Result -> String
renderResult (GraphSize ref n) = "size of " ++ renderReference ref ++ ": " ++ show n ++ " cells"
renderResult Collected = "garbage collection complete"
renderResult (Dumped file) = "wrote graph to " ++ file
renderResult (Executed (E.Returned p)) = "returned value: " ++ show p ++ " (@result)"
renderResult (Executed (E.Residual p)) = "residual action: " ++ show p ++ " (@result)"

renderError :: CommandError -> String
renderError (Unresolved ref) = "cannot resolve reference: " ++ renderReference ref
renderError (DumpFailed err) = "cannot dump graph: " ++ err
