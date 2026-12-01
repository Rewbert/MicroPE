module MicroPE.Load.Parse where

import MicroPE.Node
import MicroPE.Runtime.Machine

parseProgram :: String -> Eval ()
parseProgram inp = undefined

data Token
    = TApp
    | TDef Int
    | TRef Int
    | TLit Lit
    | TEnd

lex :: String -> Either String [Token]
lex 