-- | Render a heap graph as a combinator expression, to be emitted to the
-- REPL CLI, for instance.
module MicroPE.Render (renderGraph) where

import Control.Monad.State.Strict
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Data.List (intercalate)
import qualified MicroPE.Heap as H
import MicroPE.Heap.Ptr (Ptr)
import MicroPE.Graph (Name(..), Expr(..), Graph(..), extractGraph)
import MicroPE.Node (Node(..))

-- | Render cyclic applications as mutually recursive bindings.
renderGraph :: H.Heap -> Ptr -> Either String String
renderGraph h ptr = do
    graph <- extractGraph h ptr
    cycles <- cycleReferences graph

    bindings <- forM (S.toAscList cycles) $ \name -> do
        def <- definition graph name
        body <- expression graph cycles False def
        return (renderName name ++ " = " ++ body)

    body <- expression graph cycles False (root graph)

    return $ if null bindings then body
             else "let " ++ intercalate "\n    " bindings ++ "\nin " ++ body

-- | Render a name (by prepending an 'x'. Arbitrarily chosen)
renderName :: Name -> String
renderName (Name i) = "x" ++ show i

-- | Return the definition associated with a name
definition :: Graph -> Name -> Either String Expr
definition graph name = case M.lookup name (definitions graph) of
    Just expr -> Right expr
    Nothing -> Left ("missing definition: " ++ show name)

-- | Find references that close a cycle in a depth-first traversal.
cycleReferences :: Graph -> Either String (S.Set Name)
cycleReferences graph = do
    (_, cycles) <- execStateT (visit S.empty (root graph)) (S.empty, S.empty)
    return cycles
  where
    visit :: S.Set Name -> Expr -> StateT (S.Set Name, S.Set Name) (Either String) ()
    visit active expr = case expr of
        Apply f a -> visit active f >> visit active a
        Ref name
            | S.member name active -> modify $ \(seen, cycles) -> (seen, S.insert name cycles)
            | otherwise -> do
                (seen, _) <- get
                unless (S.member name seen) $ do
                    modify $ \(visited, cycles) -> (S.insert name visited, cycles)
                    body <- lift (definition graph name)
                    visit (S.insert name active) body
        _ -> return ()

-- | Inline shared definitions, except references needed to represent cycles.
expression :: Graph -> S.Set Name -> Bool -> Expr -> Either String String
expression graph cycles parens expr = case expr of
    Apply f a -> do
        fun <- expression graph cycles False f
        arg <- expression graph cycles True a
        let result = fun ++ " " ++ arg
        return $ if parens then "(" ++ result ++ ")" else result
    Ref name
        | S.member name cycles -> return (renderName name)
        | otherwise -> do
            d <- definition graph name
            expression graph cycles parens d
    Literal l -> return (show l)
    ArrayRef _ a -> return (show (Array a))
    DummyRef _ d -> return (show (Dummy d))
