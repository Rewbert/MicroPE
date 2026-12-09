module REPL.REPL (
    repl,
    module REPL.Monad,
    module REPL.Commands
) where

import Control.Monad.IO.Class

import MicroPE.Options
import REPL.Monad
import REPL.Commands

repl :: REPL ()
repl = do
    cmd <- nextCommand
    os <- handleCommand cmd
    mapM_ (liftIO . putStrLn . showREPLOutput) os
    repl

nextCommand :: REPL Command
nextCommand = do
    line <- liftIO $ getLine
    case parseCommand line of
        Left e -> do
            liftIO $ print e
            nextCommand
        Right c -> return c