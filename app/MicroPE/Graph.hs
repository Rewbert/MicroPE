-- | A representation of the graph where sharing is explicit. Rather than
-- a node pointing to another node (that may indicate sharing on some way),
-- this format allows a node to reference a name, which can be _resolved_ to
-- another node.
module MicroPE.Graph (
    Name(..),
    Expr(..),
    Graph(..),
    extractGraph
    ) where

import Control.Monad.State.Strict
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import qualified Data.Map.Strict as M
import qualified MicroPE.Heap as H
import MicroPE.Heap.Ptr (Ptr(..))
import MicroPE.ArrayHeap.Ptr (ArrayPtr)
import MicroPE.Node

-- | An identifier for a shared application in an extracted graph.
newtype Name = Name Int
  deriving (Eq, Ord, Show)

-- | An expression type to represent graph nodes, and references between them
data Expr
    = Apply Expr Expr       -- ^ Two expression applied to each other
    | Literal Lit           -- ^ A literal
    | Ref Name              -- ^ A reference to another expression, but the expression
                            -- itself is resolved at a later stage
    | ArrayRef Ptr ArrayPtr -- ^ Array references, only used to report error messages
    | DummyRef Ptr String   -- ^ Dummy references, only used to report error messages
    deriving (Eq, Show)

-- | A root expression and the applications it references. Definitions may be recursive.
data Graph = Graph
    { root :: Expr                   -- ^ The root of the entire graph
    , definitions :: M.Map Name Expr -- ^ Named definitions. Each definition exists because it
                                     -- is something referenced more than once from the graph.
                                     -- Graphs referenced only once are inlined at their single
                                     -- reference site, so definitions encode sharing.
    } deriving (Eq, Show)

-- | Extract the reachable graph, naming applications with multiple incoming references.
extractGraph :: H.Heap -> Ptr -> Either String Graph
extractGraph h p = do
    counts <- countReferences h p
    (expr, (_, defs)) <- runStateT (extract counts p) (IS.empty, M.empty)
    return (Graph expr defs)
  where
    extract :: IM.IntMap Int -> Ptr
            -> StateT (IS.IntSet, M.Map Name Expr) (Either String) Expr
    extract counts ptr = do
        (Ptr i, node) <- lift (follow h ptr)
        case node of
            App f a
                | IM.findWithDefault 0 i counts > 1 -> do
                    (seen, _) <- get
                    let name = Name i
                    unless (IS.member i seen) $ do
                        modify $ \(visited, defs) -> (IS.insert i visited, defs)
                        body <- Apply <$> extract counts f <*> extract counts a
                        modify $ \(visited, defs) -> (visited, M.insert name body defs)
                    return (Ref name)
                | otherwise -> Apply <$> extract counts f <*> extract counts a
            Lit l -> return (Literal l)
            Array a -> return (ArrayRef (Ptr i) a)
            Dummy d -> return (DummyRef (Ptr i) d)
            Ind _ -> lift (Left "unexpected indirection")

-- | Follow indirections, detecting cycles and unallocated cells.
follow :: H.Heap -> Ptr -> Either String (Ptr, Node)
follow h = go IS.empty
  where
    go seen p@(Ptr i)
        | IS.member i seen = Left ("indirection cycle at " ++ show p)
        | otherwise = case H.safeLookup p h of
            Nothing -> Left ("unallocated cell: " ++ show p)
            Just (Ind q) -> go (IS.insert i seen) q
            Just n -> Right (p, n)

-- | Count references to each application, visiting its children only once.
countReferences :: H.Heap -> Ptr -> Either String (IM.IntMap Int)
countReferences h start = execStateT (go start) IM.empty
  where
    go :: Ptr -> StateT (IM.IntMap Int) (Either String) ()
    go p = do
        (Ptr i, n) <- lift (follow h p)
        case n of
            App f a -> do
                counts <- get
                put $ IM.insertWith (+) i 1 counts
                unless (IM.member i counts) $ go f >> go a
            _ -> return ()

