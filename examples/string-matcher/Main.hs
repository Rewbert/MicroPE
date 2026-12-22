module Main where

-- Based on Grobauer and Lawall, "Partial Evaluation of Pattern Matching
-- in Strings, revisited", figure 15.
match :: String -> String -> Bool
match pat text = matchDynamic pat text pat []

-- The characters in matched are known to have matched the text.
matchDynamic :: String -> String -> String -> String -> Bool
matchDynamic [] _ _ _ = True
matchDynamic _ [] _ _ = False
matchDynamic remaining@(p:ps) text@(c:cs) pat matched
    | p == c = matchDynamic ps cs pat (matched ++ [p])
    | null matched = matchDynamic remaining cs pat []
    | otherwise = matchStatic pat (tail matched) text pat (tail matched)

-- Retry against known characters before inspecting the text again.
matchStatic :: String -> String -> String -> String -> String -> Bool
matchStatic remaining [] text pat matched =
    matchDynamic remaining text pat matched
matchStatic (p:ps) (c:cs) text pat matched
    | p == c = matchStatic ps cs text pat matched
    | otherwise = matchStatic pat (tail matched) text pat (tail matched)

matchABAB :: String -> Bool
matchABAB = match "abab"

main :: IO ()
main = getLine >>= print . matchABAB
