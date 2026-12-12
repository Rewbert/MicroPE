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

-- | Serialize the graph reachable from a root in combinator format.
dumpComb :: H.Heap -> Ptr -> Either DumpError T.Text
dumpComb h root = do
    (r, (labels, defs)) <- runStateT (reference root) (IM.empty, [])

    let header   = [ fromString "v7.0"
                   , fromString (show (IM.size labels))]
        contents = header ++ reverse defs ++ [r, singleton '}']

    return $ toLazyText $ foldMap (<> singleton '\n') contents
  where
    -- | Follow indirections, detecting cycles and unallocated cells.
    follow :: IS.IntSet -> Ptr -> Either DumpError (Ptr, Node)
    follow seen p@(Ptr i)
        | IS.member i seen = Left ("indirection cycle at " ++ show p)
        | otherwise = case H.safeLookup p h of
            Nothing -> Left ("unallocated cell: " ++ show p)
            Just (Ind q) -> follow (IS.insert i seen) q
            Just n -> Right (p, n)

    -- | Emit a reference, recording definitions for application nodes.
    reference :: Ptr -> StateT (IM.IntMap Int, [Builder]) (Either DumpError) Builder
    reference p = do
        (Ptr i, n) <- lift (follow IS.empty p)
        case n of
            App f a -> do
                (labels, defs) <- get
                case IM.lookup i labels of
                    Just label -> return (singleton '_' <> fromString (show label))
                    Nothing -> do
                        let label = IM.size labels
                        put (IM.insert i label labels, defs)
                        fun <- reference f
                        arg <- reference a
                        modify $ \(ls, ds) -> (ls, (fun <> singleton ' ' <> arg <> fromString " @ :" <> fromString (show label)) : ds)
                        return (singleton '_' <> fromString (show label))
            Lit l -> lift (literal l)
            Array _ -> lift (Left ("cannot dump array at " ++ show i))
            Dummy _ -> lift (Left ("cannot dump dummy at " ++ show i))
            Ind _ -> lift (Left "unexpected indirection")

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
