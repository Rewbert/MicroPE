module REPL.REPL (repl, batch, module REPL.Monad) where

import Control.Monad.IO.Class
import Control.Monad.State (gets, lift)
import Data.List (isPrefixOf)
import qualified Data.Map as M
import System.Console.Haskeline
import System.IO (hIsEOF, hPutStrLn, stderr, stdin)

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
            []                       -> ["render", "cell", "fun", "arg", "size", "dump", "dot", "execio", "specialise", "specialiseio", "update", "gc", "stats", "trace", "quit", ":q"]
            ["trace"]                -> ["on", "off", "show"]
            ["stats"]                -> ["diff"]
            ["render"]               -> references
            ["cell"]                 -> references
            ["fun"]                  -> references
            ["arg"]                  -> references
            ["size"]                 -> references
            ["dump"]                 -> references
            ["dot"]                  -> references
            ["update"]               -> references
            ["specialise"]           -> references
            ["specialiseio"]         -> references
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
        Just (Execute command) -> do
            result <- lift (runCommand command)
            outputStrLn (either id id result)
            loop

-- | Execute commands from standard input, stopping at the first error.
batch :: REPL Bool
batch = do
    eof <- liftIO $ hIsEOF stdin
    if eof then return True else do
        line <- liftIO getLine
        if null (words line) then batch else
            case parseCommand line of
                Left err -> failBatch err
                Right Quit -> return True
                Right (Execute command) -> do
                    result <- runCommand command
                    case result of
                        Left err -> failBatch err
                        Right output -> liftIO (putStrLn output) >> batch
  where
    failBatch err = liftIO (hPutStrLn stderr err) >> return False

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
runCommand :: ExecutableCommand -> REPL (Either String String)
runCommand cmd = do
    result <- executeCommand cmd
    return $ either (Left . renderError) (Right . renderResult) result
