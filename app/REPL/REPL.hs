module REPL.REPL (repl, module REPL.Monad) where

import Control.Monad.IO.Class
import Control.Monad.State (gets, lift)
import Data.List (isPrefixOf)
import qualified Data.Map as M
import System.Console.Haskeline

import REPL.Commands
import REPL.Execute
import REPL.Monad
import REPL.Parse
import REPL.Present

-- | The main REPL
repl :: REPL ()
repl = runInputT settings loop

-- | Settings for the Haskeline monad, configured so that we can get some
-- help with auto completion
settings :: Settings REPL
settings = (defaultSettings :: Settings REPL)
    { complete = completeWordWithPrev Nothing " \t" completeInput
    }

-- | Haskeline calls this function with the 'state' of the prompt, which is the
-- line of input, and the location of the cursor. The first input string is what's
-- left of the cursor, reversed, and the second string is what is to the right of
-- the cursor. I assume the first string is reversed so that modifications close to
-- the cursor can be done faster, but it matters not to me.
completeInput :: String -> String -> REPL [Completion]
completeInput left word = do
    names <- gets (M.keys . definitions)
    let references = ["@root", "@result"] ++ names

        -- based on what is to the left of the cursor, propose items that can follow
        candidates = case words (reverse left) of
            []                       -> ["render", "size", "dump", "execio", "gc", "stats", "quit", ":q"]
            ["stats"]                -> ["diff"]
            ["render"]               -> references
            ["size"]                 -> references
            ["dump"]                 -> references
            ["execio"]               -> ["run", "specialise"]
            ["execio", "run"]        -> references
            ["execio", "specialise"] -> references
            _                        -> []
    return $ map simpleCompletion $ filter (isPrefixOf word) candidates

-- | Loop. Read a command and run it, before looping again.
loop :: InputT REPL ()
loop = do
    cmd <- nextCommand
    case cmd of
        Nothing -> return ()
        Just Quit -> return ()
        Just (Execute command) -> lift (runCommand command) >> loop

-- | Read and parse the next command, returning Nothing on end of input.
nextCommand :: InputT REPL (Maybe Command)
nextCommand = do
    input <- getInputLine "> "
    case input of
      Nothing -> return Nothing
      Just line -> do
        if null (words line) then nextCommand else
            case parseCommand line of
                Left err -> outputStrLn err >> nextCommand
                Right cmd -> return (Just cmd)

-- | Execute the command and render the result
runCommand :: ExecutableCommand -> REPL ()
runCommand cmd = do
    result <- executeCommand cmd
    liftIO $ putStrLn $ either renderError renderResult result
