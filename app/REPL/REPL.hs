module REPL.REPL (repl, module REPL.Monad) where

import Control.Monad.IO.Class
import Control.Monad.State (lift)
import System.Console.Haskeline

import REPL.Commands
import REPL.Execute
import REPL.Monad
import REPL.Parse
import REPL.Present

-- | The main REPL
repl :: REPL ()
repl = runInputT defaultSettings loop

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
