-- | Dump a graph from the PE to a .comb file, so that the runtime system can
-- run the residual program
--
-- I use a lazy Text builder to achieve better performance, but I suspect that my
-- graphs will never be large enough that this will be a game changer. We will see.
module MicroPE.Dump (DumpError, dumpComb) where

import Control.Monad.State.Strict
import Data.Char (ord, isSpace)
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import Data.String (fromString)
import qualified Data.Text.Lazy as T
import Data.Text.Lazy.Builder (Builder, singleton, toLazyText)

import qualified MicroPE.Heap as H
import MicroPE.Heap.Ptr (Ptr(..))
import MicroPE.Node

-- | Errors that may be reported are simply strings
type DumpError = String

type ReferenceCounts = IM.IntMap Int
type AppLabels = IM.IntMap Int

-- | Serialize the graph reachable from a root in combinator format.
dumpComb :: H.Heap -> Ptr -> Either DumpError T.Text
dumpComb h root = do
    counts <- countReferences h root
    (r, labelCount) <- emitRoot h counts root

    let header   = [ fromString "v7.0"
                   , fromString (show labelCount)]
        contents = header ++ [r <> singleton '}']

    return $ toLazyText $ foldMap (<> singleton '\n') contents

-- | Emit the root expression and return the number of labels it defines.
emitRoot :: H.Heap -> ReferenceCounts -> Ptr -> Either DumpError (Builder, Int)
emitRoot h counts root = do
    (r, labels) <- runStateT (reference h counts mempty root) IM.empty
    return (r, IM.size labels)

-- | Emit an expression, defining shared applications at their first use.
reference :: H.Heap -> ReferenceCounts -> Builder -> Ptr
          -> StateT AppLabels (Either DumpError) Builder
reference h counts afterLabel p = do
    (Ptr i, n) <- lift (follow h p)
    case n of
        App f a
            -- if the application node is referenced more than once, it is emitted
            -- as a label
            | IM.findWithDefault 0 i counts > 1 -> do
                labels <- get
                case IM.lookup i labels of
                    Just label ->
                        return (singleton '_' <> fromString (show label) <> singleton ' ')
                    Nothing -> do
                        let label = IM.size labels
                        -- Reserve the label before descending so back edges can use it.
                        put $ IM.insert i label labels
                        body <- application f a
                        -- The runtime expects a space after the label number.
                        return (body <> singleton ':'
                                     <> fromString (show label)
                                     <> singleton ' ' <> afterLabel)
            | otherwise -> application f a
        Lit l -> lift ((<> singleton ' ') <$> literal l)
        Array _ -> lift (Left ("cannot dump array at " ++ show i))
        Dummy _ -> lift (Left ("cannot dump dummy at " ++ show i))
        Ind _ -> lift (Left "unexpected indirection")
  where
    application :: Ptr -> Ptr -> StateT AppLabels (Either DumpError) Builder
    application f a = do
        fun <- reference h counts (singleton '\n') f
        arg <- reference h counts (singleton '\n') a
        return (fun <> arg <> fromString "@ ")

-- | Count references to each application, visiting its children only once.
countReferences :: H.Heap -> Ptr -> Either DumpError (IM.IntMap Int)
countReferences h root = execStateT (go root) IM.empty
  where
    go :: Ptr -> StateT ReferenceCounts (Either DumpError) ()
    go p = do
        (Ptr i, n) <- lift (follow h p)
        case n of
            App f a -> do
                counts <- get
                -- inserts (i, 1) if it was not already present
                put $ IM.insertWith (+) i 1 counts

                -- if i was not already in the map, we visit the
                -- children.
                unless (IM.member i counts) $ do
                    go f
                    go a
            _ -> return ()

-- | Follow indirections, detecting cycles and unallocated cells.
follow :: H.Heap -> Ptr -> Either DumpError (Ptr, Node)
follow h = go IS.empty
  where
    go seen p@(Ptr i)
        | IS.member i seen = Left ("indirection cycle at " ++ show p)
        | otherwise = case H.safeLookup p h of
            Nothing -> Left ("unallocated cell: " ++ show p)
            Just (Ind q) -> go (IS.insert i seen) q
            Just n -> Right (p, n)

-- | Encode a literal in combinator format.
literal :: Lit -> Either DumpError Builder
literal l = case l of
    LInt i -> Right (singleton '#' <> fromString (show i))

    LDouble d | not (isNaN d || isInfinite d) -> Right (singleton '&' <> fromString (show d))
              | otherwise -> Left "cannot dump non-finite double"

    LUStr s | all ((< 256) . ord) s -> Right (singleton '"' <> foldMap byte s <> singleton '"')
            | otherwise -> Left "string contains a non-byte character"

    LPrim s | validWord s && head s `notElem` "@}#_:&\"^![" -> Right (fromString s)
            | otherwise -> Left ("cannot dump primitive: " ++ show s)

    LForImp s | validWord s -> Right (singleton '^' <> fromString s)
              | otherwise -> Left ("cannot dump foreign import: " ++ show s)

-- | Check whether a string can be emitted as a single word.
-- The combinator format uses whitespace, so if a foreign import name etc uses them,
-- it would break.
validWord :: String -> Bool
validWord s = not (null s) && not (any isSpace s)

-- | Encode a byte as a decimal escape.
byte :: Char -> Builder
byte c = singleton '\\' <> fromString (show (ord c)) <> singleton '&'
