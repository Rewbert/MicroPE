module MicroPE.Load.Lex (
    Token(..),
    lexHeader,
    lexComb
) where

import Data.Bifunctor
import Data.Char
import Text.Read

import MicroPE.Node

-- | Tokens produced by the lexer
data Token
    = TApp     -- ^ @
    | TDef Int -- ^ :
    | TRef Int -- ^ _
    | TLit Lit -- ^ #, u-, etc
    | TEnd

-- | The header of a combinator file always lists the combinator format version,
-- and the number of labels that the combinator file defines
lexHeader :: String -> Either String ((String, Int), String)
lexHeader s =
    let (v, r) = break (== '\n') s
    in case lexInt (drop 1 r) of
         Left err      -> Left err
         Right (n, r') -> Right ((v, n), r')

-- | Lex the next token and return it along with the remaining input.
-- Returns Nothing at end of input.
nextToken :: String -> Either String (Maybe (Token, String))
nextToken s = case dropWhile isSpace s of
    []      -> Right Nothing
    '@' : r -> tok TApp r
    '}' : r -> tok TEnd r
    '#' : '#' : _ -> Left "64-bit integer literals are not supported"
    '#' : r -> num (TLit . LInt) r
    '_' : r -> num TRef r
    ':' : r -> num TDef r
    '&' : '&' : _ -> Left "float literals are not supported"
    '&' : r -> word (fmap (TLit . LDouble) . lexDouble) r
    '"' : r -> lexString r >>= \(str, r') -> tok (TLit (LUStr str)) r'
    '^' : r -> word (Right . TLit . LForImp) r
    '!' : _ -> Left "ticks are not supported"
    '[' : _ -> Left "arrays are not supported"
    '%' : _ -> Left "GMP integer literals are not supported"
    ';' : _ -> Left "function pointer literals are not supported"
    r       -> word (Right . TLit . LPrim) r
  where
    tok t r = Right (Just (t, r))

    num f r = case lexInt r of
        Left err      -> Left err
        Right (i, r') -> tok (f i) r'

    -- Primitives, FFI names and doubles are terminated only by whitespace
    word f r = let (w, r') = break isSpace r
               in case f w of
                    Left err -> Left err
                    Right t  -> tok t r'

-- | Lex an Int. Checks whether the Int is prefixed by a negation sign, and
-- then naturally negates the parsed Int
lexInt :: String -> Either String (Int, String)
lexInt s = case s of
    '-' : r -> first negate <$> digits r
    _       -> digits s
  where
    digits :: String -> Either String (Int, String)
    digits r = case span (flip elem "0123456789") r of
        ([], _)  -> Left $ "expected digits at: " ++ take 20 r
        (ds, r') -> Right (read ds, r')

-- | Lex a double
lexDouble :: String -> Either String Double
lexDouble w = maybe (Left $ "malformed double: " ++ w) Right (readMaybe w)

-- | Decode a v7.2 quoted byte literal.
lexString :: String -> Either String (String, String)
lexString s = case s of
    [] -> Left "unterminated string literal"
    '"' : r -> Right ([], r)
    '\\' : c : r | c `elem` "\"^|\\" -> add c r
                  | c == '?' -> add (chr 0x7f) r
                  | c == '_' -> add (chr 0xff) r
    '^' : c : r | c >= ' ' && c <= '_' ->
        add (chr (if c < '@' then ord c - 0x20 else ord c + 0x40)) r
    '|' : c : r | c >= ' ' && c <= '~' -> add (chr (ord c + 0x80)) r
    c : r | c >= ' ' && c <= '~' && c `notElem` "\\^|" -> add c r
    _ -> Left $ "malformed byte string at: " ++ take 20 s
  where
    add :: Char -> String -> Either String (String, String)
    add c r = first (c :) <$> lexString r

-- | Lex the contents of a combinator file
-- NOTE: You must have 'lexed off' the combinator version with @lexHeader@ first.
lexComb :: String -> Either String [Token]
lexComb s = case nextToken s of
    Left err            -> Left err
    Right Nothing       -> Right []
    Right (Just (t, r)) -> case lexComb r of
        Left err -> Left err
        Right ts -> Right (t : ts)
