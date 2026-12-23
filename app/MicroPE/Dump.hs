-- | Dump a graph from the PE to a .comb file, so that the runtime system can
-- run the residual program
--
-- I use a lazy Text builder to achieve better performance, but I suspect that my
-- graphs will never be large enough that this will be a game changer. We will see.
module MicroPE.Dump (DumpError, dumpComb) where

import Control.Monad.State.Strict
import Data.Char (ord, isSpace)
import qualified Data.Map.Strict as M
import Data.String (fromString)
import qualified Data.Text.Lazy as T
import Data.Text.Lazy.Builder (Builder, singleton, toLazyText)

import qualified MicroPE.Heap as H
import MicroPE.Heap.Ptr (Ptr(..))
import MicroPE.Graph (Name, Expr(..), Graph(..), extractGraph)
import MicroPE.Node
import MicroPE.Runtime.Program (CombVersion(..))

-- | Errors that may be reported are simply strings
type DumpError = String

type AppLabels = M.Map Name Int

-- | Serialize the graph reachable from a root in combinator format.
dumpComb :: CombVersion -> H.Heap -> Ptr -> Either DumpError T.Text
dumpComb version h ptr = do
    graph <- extractGraph h ptr
    (r, labelCount) <- emitRoot graph

    let header   = [ fromString (versionHeader version)
                   , fromString (show labelCount)]
        contents = header ++ [r <> singleton '}']

    return $ toLazyText $ foldMap (<> singleton '\n') contents

versionHeader :: CombVersion -> String
versionHeader V72 = "v7.2"

-- | Emit the root expression and return the number of labels it defines.
emitRoot :: Graph -> Either DumpError (Builder, Int)
emitRoot graph = do
    (r, labels) <- runStateT (reference (definitions graph) mempty (root graph)) M.empty
    return (r, M.size labels)

-- | Emit an expression, defining shared applications at their first use.
reference :: M.Map Name Expr -> Builder -> Expr
          -> StateT AppLabels (Either DumpError) Builder
reference defs afterLabel expr = case expr of
    Ref name -> do
        labels <- get
        case M.lookup name labels of
            -- defintion was already emitted, return its label
            Just label -> return (singleton '_' <> fromString (show label) <> singleton ' ')

            -- first time we reference this definition, so we must fetch it and
            -- emit it before we can reference it
            Nothing -> do
                body <- case M.lookup name defs of
                    Just definition -> return definition
                    Nothing -> lift (Left ("missing definition: " ++ show name))

                let label = M.size labels

                -- Reserve the label before descending so back edges can use it.
                put $ M.insert name label labels
                result <- reference defs mempty body
                -- The runtime expects a space after the label number.
                return (result <> singleton ':' <> fromString (show label)
                               <> singleton ' ' <> afterLabel)

    Apply f a -> do
        fun <- reference defs (singleton '\n') f
        arg <- reference defs (singleton '\n') a
        return (fun <> arg <> fromString "@ ")

    Literal l -> lift ((<> singleton ' ') <$> literal l)
    ArrayRef (Ptr i) _ -> lift (Left ("cannot dump array at " ++ show i))
    DummyRef (Ptr i) _ -> lift (Left ("cannot dump dummy at " ++ show i))

-- | Encode a literal in combinator format.
literal :: Lit -> Either DumpError Builder
literal l = case l of
    LInt i -> Right (singleton '#' <> fromString (show i))

    LDouble d | not (isNaN d || isInfinite d) -> Right (singleton '&' <> fromString (show d))
              | otherwise -> Left "cannot dump non-finite double"

    LUStr s | all ((< 256) . ord) s -> Right (singleton '"' <> foldMap byte s <> singleton '"')
            | otherwise -> Left "string contains a non-byte character"

    LPrim s | s `elem` primitives && s `notElem` unavailable71 -> Right (fromString s)
            | otherwise -> Left ("cannot dump primitive: " ++ show s)

    LForImp s | validWord s -> Right (singleton '^' <> fromString s)
              | otherwise -> Left ("cannot dump foreign import: " ++ show s)

-- | Check whether a string can be emitted as a single word.
-- The combinator format uses whitespace, so if a foreign import name etc uses them,
-- it would break.
validWord :: String -> Bool
validWord s = not (null s) && not (any isSpace s)

-- Internal nodes, PE annotations and names absent from the pinned runtime.
unavailable71 :: [String]
unavailable71 = [ "BININT1", "BININT2", "UNINT1", "UNDBL1", "BINDBL1", "BINDBL2"
                , "BINBS1", "BINBS2", "IO.>>='", "IO.getTimeMilli"
                , "peekCAString", "peekCAStringLen", "bs+++"
                , "nounroll", "observe", "unrollifstatic" ]

-- | Encode a byte using the v7.2 quoted-string representation.
byte :: Char -> Builder
byte c
    | n < 0x20 = pair '^' (n + 0x20)
    | c `elem` "\"^|\\" = singleton '\\' <> singleton c
    | n < 0x7f = singleton c
    | n == 0x7f = fromString "\\?"
    | n < 0xa0 = pair '^' (n - 0x40)
    | n < 0xff = pair '|' (n - 0x80)
    | otherwise = fromString "\\_"
  where
    n :: Int
    n = ord c

    pair :: Char -> Int -> Builder
    pair prefix value = singleton prefix <> singleton (toEnum value)
