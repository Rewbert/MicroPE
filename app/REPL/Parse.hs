module REPL.Parse (parseCommand) where

import Data.List (stripPrefix)
import Data.Char (toLower)
import System.FilePath (takeExtension)
import Text.Read (readMaybe)

import MicroPE.Eval (Mode(..))
import MicroPE.Heap.Ptr (Ptr(..))
import MicroPE.Node (Lit(..))
import REPL.Commands

parseCommand :: String -> Either String Command
parseCommand line = case words line of
    ["render", ref] -> Execute . Query . Render <$> reference ref
    ["cell", ref] -> Execute . Query . Cell <$> reference ref
    ["fun", ref] -> Execute . Query . Fun <$> reference ref
    ["arg", ref] -> Execute . Query . Arg <$> reference ref
    ["size", ref] -> Execute . Query . Size <$> reference ref
    ["dump", ref, file] -> Execute . Query . (`Dump` file) <$> reference ref
    ["dot", ref] -> Execute . Query . (`Dot` Nothing) <$> reference ref
    ["dot", ref, file] -> Execute . Query <$> (Dot <$> reference ref <*> (Just . (,) file <$> dotFormat file))
    ["execio", mode, ref] -> Execute . Transform <$> (ExecIO <$> reference ref <*> parseMode mode)
    ["specialise", ref, n] -> Execute . Transform <$> (SpecialiseGraph <$> reference ref <*> arity n)
    ["specialiseio", ref, n] -> Execute . Transform <$> (SpecialiseIO <$> reference ref <*> arity n)
    ["update", ref, node] -> Execute . Transform <$> (Update <$> reference ref <*> updateNode node)
    ["gc"] -> Right (Execute (Manage GC))
    ["stats"] -> Right (Execute (Query (Statistics False)))
    ["stats", "diff"] -> Right (Execute (Query (Statistics True)))
    ["trace", "on", n] -> Execute . Manage . StartTrace <$> positive n
    ["trace", "off"] -> Right (Execute (Manage StopTrace))
    ["trace", "show"] -> Right (Execute (Query ShowTrace))
    ["quit"] -> Right Quit
    [":q"] -> Right Quit
    [] -> Left "empty command"
    _ -> Left "usage: render REF | cell REF | fun REF | arg REF | size REF | dump REF FILE | dot REF [FILE.png|FILE.pdf] | execio (run|specialise) REF | specialise REF ARITY | specialiseio REF ARITY | update REF NODE | gc | stats [diff] | trace (on N|off|show) | quit"
  where
    parseMode "run" = Right Run
    parseMode "specialise" = Right Specialise
    parseMode _ = Left "mode must be run or specialise"
    arity s = case readMaybe s of
        Just n | n >= 0 -> Right n
        _ -> Left "arity must be a non-negative integer"
    positive s = case readMaybe s of
        Just n | n > 0 -> Right n
        _ -> Left "trace size must be a positive integer"
    dotFormat file = case map toLower (takeExtension file) of
        ".png" -> Right PNG
        ".pdf" -> Right PDF
        _ -> Left "dot output file must have a .png or .pdf extension"

updateNode :: String -> Either String UpdateNode
updateNode ('#':s) = case readMaybe s of
    Just i -> Right (UpdateLit (LInt i))
    Nothing -> Left "invalid integer literal"
updateNode ('&':s) = case readMaybe s of
    Just d -> Right (UpdateLit (LDouble d))
    Nothing -> Left "invalid double literal"
updateNode ('^':s)
    | not (null s) = Right (UpdateLit (LForImp s))
    | otherwise = Left "invalid foreign import"
updateNode ('*':s@(_:_)) = UpdateInd <$> reference s
updateNode s = case splitApplication s of
    (f, '@':a) | not (null f) && not (null a) -> UpdateApp <$> reference f <*> reference a
    (_, '@':_) -> Left "invalid application node"
    _ | not (null s) -> Right (UpdateLit (LPrim s))
      | otherwise -> Left "invalid node"
  where
    splitApplication ('@':rest) = let (f, a) = break (== '@') rest in ('@':f, a)
    splitApplication str = break (== '@') str

-- | Resolves a named graph into a Reference.
-- Accepted names are
--  - ptr<n>, where n is a heap cell
--  - @root, the program root
--  - @result, the last computed result
--  - otherwise, the given name is assumed to be the name of a definition.
reference :: String -> Either String Reference
reference "@root" = Right ProgramRoot
reference "@result" = Right LastResult
reference "" = Left "invalid reference"
reference s = case stripPrefix "ptr<" s of
    Just rest -> case reverse rest of
        '>':digits -> case readMaybe (reverse digits) of
            Just n | n >= 0 -> Right (ByCell (Ptr n))
            _ -> Left "invalid cell reference"
        _ -> Left "invalid cell reference"
    Nothing -> Right (ByName s)
