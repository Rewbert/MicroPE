module REPL.Execute (Result(..), CommandError(..), executeCommand) where

import Control.Monad.State
import Control.Monad.Reader (asks)
import Control.Exception (IOException, try)
import qualified Data.IntSet as IS
import qualified Data.Map as M
import qualified Data.Text.Lazy.IO as T
import qualified Data.Text.Lazy as Text
import System.Exit (ExitCode(..))
import System.Process (proc, readCreateProcessWithExitCode)

import qualified MicroPE.Eval as E
import MicroPE.Dump (dumpComb)
import MicroPE.Dot (renderDot)
import MicroPE.Render (renderGraph)
import MicroPE.GC (gcWithAdditionalRoots)
import qualified MicroPE.Heap as H
import MicroPE.Heap.Ptr (Ptr(..))
import MicroPE.Node (Node(..))
import MicroPE.Options (optCollStats)
import MicroPE.Runtime.Machine (heap, stats, reductionTrace)
import qualified MicroPE.Runtime.Machine as Machine
import MicroPE.Runtime.Stats (Stats, diffStats, emptyStats)
import MicroPE.Runtime.Trace (TraceEntry, startTrace, traceEnabled, traceEntries)
import Data.Foldable (toList)
import REPL.Commands
import REPL.Monad

-- | Different results of REPL commands, to be rendered at the callers whim
data Result
    = Rendered String         -- ^ Rendered combinator expression
    | CellContents Ptr Node   -- ^ The node stored at a cell
    | GraphSize Reference Int -- ^ The referenced graph had this size
    | Collected               -- ^ Garbage was collected
    | Executed E.Outcome      -- ^ Something was executed, with this outcome
    | Specialised Ptr         -- ^ Root of the specialised graph
    | Dumped FilePath         -- ^ Dumped the reachable graph to the filepath.
                              -- NOTE: I should add more info here, for a more interesting
                              -- message (name of graph, size of comb file, etc).
    | StatisticsResult Stats
    | NoStatistics
    | StatisticsDisabled
    | Updated Ptr Node
    | DotRendered Text.Text
    | DotWritten FilePath
    | TraceResult [TraceEntry]
    | TraceStarted Int
    | TraceStopped

-- | Different errors that can be encountered while executing commands
data CommandError
    = Unresolved Reference -- ^ The reference could not be resolved
    | RenderFailed String  -- ^ An error was encountered while rendering the graph
    | DumpFailed String    -- ^ An error was encountered while dumping the graph
    | NotApplication Reference -- ^ The referenced node is not an application
    | DotFailed String

-- | Resolve a reference to a heap pointer
resolve :: Reference -> REPL (Maybe Ptr)
resolve ref = do
    st <- get
    h <- lift $ gets heap
    let ptr = case ref of
            ByName name -> M.lookup name (definitions st)
            ByCell p -> Just p
            ProgramRoot -> Just (root st)
            LastResult -> lastResult st
    
    -- before a pointer is returned, ensure that it is allocated
    return $ do
        p <- ptr
        if H.isAllocated p h then Just p else Nothing

-- | Execute a command. This function dispatches commands to more specific executors.
executeCommand :: ExecutableCommand -> REPL (Either CommandError Result)
executeCommand (Query cmd) = executeQuery cmd
executeCommand (Manage cmd) = executeManage cmd
executeCommand (Transform cmd) = do
    before <- lift $ gets stats
    result <- executeTransform cmd
    after <- lift $ gets stats
    case result of
        Left _ -> return ()
        Right _ -> modify $ \st ->
            let previous = case lastStats st of
                    Nothing -> emptyStats
                    Just _  -> before
            in st { lastStats = Just (previous, after) }
    return result

-- | Execute query commands
executeQuery :: QueryCommand -> REPL (Either CommandError Result)
executeQuery ShowTrace = do
    entries <- lift $ gets (toList . traceEntries . reductionTrace)
    return $ Right (TraceResult entries)
executeQuery (Statistics diff) = do
    enabled <- lift $ asks (optCollStats . fst)
    snapshots <- gets lastStats
    return $ Right $
        if not enabled
        then StatisticsDisabled
        else case snapshots of
            Nothing -> NoStatistics
            Just (before, after) -> StatisticsResult $
                if diff
                    then diffStats after before
                    else after
executeQuery (Render ref) = do
    ptr <- resolve ref
    case ptr of
        Nothing -> return $ Left (Unresolved ref)
        Just p -> do
            h <- lift $ gets heap
            return $ either (Left . RenderFailed) (Right . Rendered) (renderGraph h p)
executeQuery (Cell ref) = do
    ptr <- resolve ref
    h <- lift $ gets heap
    return $ case ptr of
        Nothing -> Left (Unresolved ref)
        Just p -> case H.safeLookup p h of
            Nothing -> Left (Unresolved ref)
            Just node -> Right (CellContents p node)
executeQuery (Fun ref) = applicationComponent ref (\f _ -> f)
executeQuery (Arg ref) = applicationComponent ref (\_ a -> a)
executeQuery (Size ref) = withReference ref $ \p -> do
    h <- lift $ gets heap
    return $ GraphSize ref (IS.size (reachable h [p] IS.empty))
executeQuery (Dump ref file) = do
    ptr <- resolve ref
    case ptr of
        Nothing -> return $ Left (Unresolved ref)
        Just p -> do
            h <- lift $ gets heap
            version <- gets combVersion
            case dumpComb version h p of
                Left err -> return $ Left (DumpFailed err)
                Right contents -> do
                    result <- liftIO $ try (T.writeFile file contents) :: REPL (Either IOException ())
                    return $ either (Left . DumpFailed . show) (const (Right (Dumped file))) result
executeQuery (Dot ref destination) = do
    ptr <- resolve ref
    case ptr of
        Nothing -> return $ Left (Unresolved ref)
        Just p -> do
            h <- lift $ gets heap
            case renderDot h p of
                Left err -> return $ Left (DotFailed err)
                Right contents -> case destination of
                    Nothing -> return $ Right (DotRendered contents)
                    Just (file, format) -> do
                        let formatArg = case format of
                                PNG -> "-Tpng"
                                PDF -> "-Tpdf"

                        result <- liftIO $ try (readCreateProcessWithExitCode
                            (proc "dot" [formatArg, "-o", file]) (Text.unpack contents))
                            :: REPL (Either IOException (ExitCode, String, String))

                        return $ case result of
                            Left err -> Left (DotFailed (show err))
                            Right (ExitSuccess, _, _) -> Right (DotWritten file)
                            Right (code, _, err) -> Left (DotFailed ("dot exited with " ++ show code ++ ": " ++ err))

-- | Resolve the reference to an underlying application node, and apply the selector
-- to it to select one of the nodes. Errors are returned if the node is not an application
-- node, the reference cannot be resolved, etc.
applicationComponent :: Reference -> (Ptr -> Ptr -> Ptr) -> REPL (Either CommandError Result)
applicationComponent ref select = do
    ptr <- resolve ref
    h <- lift $ gets heap
    case ptr of
        Nothing -> return $ Left (Unresolved ref)
        Just p -> case H.lookup p h of
            App f a -> do
                let component = select f a
                case H.safeLookup component h of
                    Nothing -> return $ Left (Unresolved (ByCell component))
                    Just node -> do
                        modify $ \st -> st { lastResult = Just component }
                        return $ Right (CellContents component node)
            _ -> return $ Left (NotApplication ref)

-- | Execute transform commands
executeTransform :: TransformCommand -> REPL (Either CommandError Result)
executeTransform (ExecIO ref mode) = withReference ref $ \p -> do
    outcome <- lift $ E.execIO mode p
    let result = case outcome of
            E.Returned v -> v
            E.Residual r -> r
    modify $ \st -> st { lastResult = Just result }
    return $ Executed outcome
executeTransform (SpecialiseGraph ref n) = withReference ref $ \p -> do
    result <- lift $ E.specialise p n
    modify $ \st -> st { lastResult = Just result }
    return $ Specialised result
executeTransform (SpecialiseIO ref n) = withReference ref $ \p -> do
    result <- lift $ E.specialiseIO p n
    modify $ \st -> st { lastResult = Just result }
    return $ Specialised result
executeTransform (Update ref newNode) = do
    target <- resolve ref
    case target of
        Nothing -> return $ Left (Unresolved ref)
        Just p -> do
            node <- resolveNode newNode
            case node of
                Left err -> return $ Left err
                Right n -> do
                    lift $ Machine.update p n
                    return $ Right (Updated p n)

resolveNode :: UpdateNode -> REPL (Either CommandError Node)
resolveNode (UpdateLit lit) = return $ Right (Lit lit)
resolveNode (UpdateInd ref) = fmap Ind <$> resolveNodeReference ref
resolveNode (UpdateApp fun arg) = do
    f <- resolveNodeReference fun
    a <- resolveNodeReference arg
    return $ App <$> f <*> a

resolveNodeReference :: Reference -> REPL (Either CommandError Ptr)
resolveNodeReference ref = maybe (Left (Unresolved ref)) Right <$> resolve ref

-- | Execute management commands
executeManage :: ManageCommand -> REPL (Either CommandError Result)
executeManage GC = do
    rs <- replRoots <$> get
    lift $ gcWithAdditionalRoots rs
    return $ Right Collected
executeManage (StartTrace n) = do
    lift $ modify' $ \m -> m { reductionTrace = startTrace n }
    return $ Right (TraceStarted n)
executeManage StopTrace = do
    lift $ modify' $ \m -> m { reductionTrace = (reductionTrace m) { traceEnabled = False } }
    return $ Right TraceStopped

-- | Run a REPL command with a reference. The reference will be resolved, after
-- which the REPL command is invoked.
withReference :: Reference -> (Ptr -> REPL Result) -> REPL (Either CommandError Result)
withReference ref action = do
    ptr <- resolve ref
    case ptr of
        Nothing -> return $ Left (Unresolved ref)
        Just p -> Right <$> action p

-- Count all reachable graph cells, including indirections
-- NOTE: counts arrays are leaves, whereas we should really 'follow' them into the
-- array heap and sum the sizes of all they point to.
reachable :: H.Heap -> [Ptr] -> IS.IntSet -> IS.IntSet
reachable _ [] seen = seen
reachable h (p@(Ptr i):ps) seen
    | IS.member i seen = reachable h ps seen
    | otherwise = reachable h (children (H.lookup p h) ++ ps) (IS.insert i seen)
  where
    children (App f a) = [f, a]
    children (Ind q) = [q]
    children _ = []
