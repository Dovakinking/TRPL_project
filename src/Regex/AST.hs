module Regex.AST
  ( Regex(..)
  , prettyRegex
  , isMeta
  ) where

import Data.Char (isSpace)

-- | Abstract syntax tree of the supported regular-expression language.
-- Empty denotes the empty language, Eps denotes {epsilon}.
data Regex
  = Empty
  | Eps
  | Sym Char
  | Alt Regex Regex
  | Seq Regex Regex
  | Star Regex
  | Plus Regex
  | Opt Regex
  deriving (Eq, Show)

-- | Characters that have a syntactic meaning in the input language.
isMeta :: Char -> Bool
isMeta c = c `elem` "()|*+?\\" || c == 'ε' || c == '∅' || isSpace c

-- | Pretty-printer used only for diagnostics. It keeps parentheses where
-- they are needed to preserve precedence.
prettyRegex :: Regex -> String
prettyRegex = go 0
  where
    -- precedence: Alt < Seq < postfix operators < atom
    go :: Int -> Regex -> String
    go _ Empty = "∅"
    go _ Eps = "ε"
    go _ (Sym c) = prettySym c
    go p (Alt a b) = parens (p > 1) (go 1 a ++ "|" ++ go 1 b)
    go p (Seq a b) = parens (p > 2) (go 2 a ++ go 2 b)
    go p (Star r) = parens (p > 3) (go 3 r ++ "*")
    go p (Plus r) = parens (p > 3) (go 3 r ++ "+")
    go p (Opt r)  = parens (p > 3) (go 3 r ++ "?")

    parens True s = "(" ++ s ++ ")"
    parens False s = s

    prettySym c
      | isMeta c = '\\' : [c]
      | otherwise = [c]
