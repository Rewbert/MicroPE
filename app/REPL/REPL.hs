module REPL.REPL (repl, module REPL.Monad) where

import Control.Monad.IO.Class
import System.IO (hFlush, isEOF, stdout)

import REPL.Commands
import REPL.Execute
import REPL.Monad
import REPL.Parse
import REPL.Present

-- | The main REPL
repl :: REPL ()
repl = do
    cmd <- nextCommand
    case cmd of
        Nothing -> return ()
        Just Quit -> return ()
        Just (Execute command) -> runCommand command >> repl

prompt :: IO ()
prompt = putStr "> " >> hFlush stdout

-- | Read and parse the next command, returning Nothing on end of input.
nextCommand :: REPL (Maybe Command)
nextCommand = do
    liftIO prompt
    eof <- liftIO isEOF
    if eof then return Nothing else do
        line <- liftIO getLine
        if null (words line) then nextCommand else
            case parseCommand line of
                Left err -> liftIO (putStrLn err) >> nextCommand
                Right cmd -> return (Just cmd)

-- | Execute the command and render the result
runCommand :: ExecutableCommand -> REPL ()
runCommand cmd = do
    result <- executeCommand cmd
    liftIO $ putStrLn $ either renderError renderResult result
