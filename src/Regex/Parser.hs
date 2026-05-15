module Regex.Parser
  ( parseRegex
  , grammarHelp
  ) where

import Data.Char (isSpace)
import Regex.AST

-- The parser is a small hand-written recursive-descent parser. It implements
-- the grammar from README.md/report/formal_report.tex and deliberately avoids
-- external dependencies: the project can be built with only base + containers.

type Parser a = String -> Either String (a, String)

-- | Parse the whole input string as a regular expression.
parseRegex :: String -> Either String Regex
parseRegex input = do
  (r, rest) <- parseAlt input
  case dropWhile isSpace rest of
    [] -> Right r
    xs -> Left $ "Unexpected input near: " ++ take 30 xs

-- | Human-readable grammar fragment for --help.
grammarHelp :: String
grammarHelp = unlines
  [ "Syntax:"
  , "  regex   ::= alt"
  , "  alt     ::= concat (\"|\" concat)*"
  , "  concat  ::= repeat*"
  , "  repeat  ::= atom (\"*\" | \"+\" | \"?\")*"
  , "  atom    ::= literal | escaped | \"(\" regex \")\" | \"ε\" | \"∅\""
  , ""
  , "Whitespace between tokens is ignored. Use an escape, e.g. '\\ ',"
  , "to make a whitespace character a literal alphabet symbol."
  , "Escapes: \\e is epsilon, \\0 is the empty language, and any"
  , "other escaped character is interpreted literally."
  ]

parseAlt :: Parser Regex
parseAlt input = do
  (left, rest) <- parseConcat input
  parseAltTail left rest

parseAltTail :: Regex -> Parser Regex
parseAltTail left input =
  case dropWhile isSpace input of
    ('|' : rest) -> do
      (right, rest') <- parseConcat rest
      parseAltTail (Alt left right) rest'
    rest -> Right (left, rest)

-- Concatenation is implicit. An empty concatenation is epsilon; this makes
-- expressions such as "a|" and "(ab|)" valid abbreviations for a|epsilon.
parseConcat :: Parser Regex
parseConcat input = go [] input
  where
    go acc s =
      case dropWhile isSpace s of
        [] -> done acc []
        xs@(')' : _) -> done acc xs
        xs@('|' : _) -> done acc xs
        xs -> do
          (r, rest) <- parseRepeat xs
          go (r : acc) rest

    done [] rest = Right (Eps, rest)
    done xs rest = Right (foldr1 Seq (reverse xs), rest)

parseRepeat :: Parser Regex
parseRepeat input = do
  (atom, rest) <- parseAtom input
  parseRepeatTail atom rest

parseRepeatTail :: Regex -> Parser Regex
parseRepeatTail r input =
  case dropWhile isSpace input of
    ('*' : rest) -> parseRepeatTail (Star r) rest
    ('+' : rest) -> parseRepeatTail (Plus r) rest
    ('?' : rest) -> parseRepeatTail (Opt r) rest
    rest -> Right (r, rest)

parseAtom :: Parser Regex
parseAtom input =
  case dropWhile isSpace input of
    [] -> Left "Unexpected end of input: expected an atom"
    ('(' : rest) -> do
      (r, rest') <- parseAlt rest
      case dropWhile isSpace rest' of
        (')' : rest'') -> Right (r, rest'')
        _ -> Left "Expected ')'"
    ('\\' : rest) -> parseEscape rest
    ('ε' : rest) -> Right (Eps, rest)
    ('∅' : rest) -> Right (Empty, rest)
    (c : rest)
      | c `elem` ")|*+?" -> Left $ "Unexpected metacharacter: " ++ [c]
      | isSpace c -> parseAtom rest
      | otherwise -> Right (Sym c, rest)

parseEscape :: Parser Regex
parseEscape input =
  case input of
    [] -> Left "Backslash at end of input"
    ('e' : rest) -> Right (Eps, rest)
    ('0' : rest) -> Right (Empty, rest)
    (c : rest) -> Right (Sym c, rest)
