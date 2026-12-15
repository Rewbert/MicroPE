module REPL.Parse (parseCommand) where

import Data.List (stripPrefix)
import Text.Read (readMaybe)

import MicroPE.Eval (Mode(..))
import MicroPE.Heap.Ptr (Ptr(..))
import REPL.Commands

parseCommand :: String -> Either String Command
parseCommand line = case words line of
    ["render", ref] -> Execute . Query . Render <$> reference ref
    ["cell", ref] -> Execute . Query . Cell <$> reference ref
    ["size", ref] -> Execute . Query . Size <$> reference ref
    ["dump", ref, file] -> Execute . Query . (`Dump` file) <$> reference ref
    ["execio", mode, ref] -> Execute . Transform <$> (ExecIO <$> reference ref <*> parseMode mode)
    ["gc"] -> Right (Execute (Manage GC))
    ["stats"] -> Right (Execute (Query (Statistics False)))
    ["stats", "diff"] -> Right (Execute (Query (Statistics True)))
    ["quit"] -> Right Quit
    [":q"] -> Right Quit
    [] -> Left "empty command"
    _ -> Left "usage: render REF | cell REF | size REF | dump REF FILE | execio (run|specialise) REF | gc | stats [diff] | quit"
  where
    parseMode "run" = Right Run
    parseMode "specialise" = Right Specialise
    parseMode _ = Left "mode must be run or specialise"

-- | Resolves a named graph into a Reference.
-- Accepted names are
--  - ptr<n>, where n is a heap cell
--  - @root, the program root
--  - @result, the last computed result
--  - otherwise, the given name is assumed to be the name of a definition.
reference :: String -> Either String Reference
reference "@root" = Right ProgramRoot
reference "@result" = Right LastResult
reference s = case stripPrefix "ptr<" s of
    Just rest -> case reverse rest of
        '>':digits -> case readMaybe (reverse digits) of
            Just n | n >= 0 -> Right (ByCell (Ptr n))
            _ -> Left "invalid cell reference"
        _ -> Left "invalid cell reference"
    Nothing -> Right (ByName s)
