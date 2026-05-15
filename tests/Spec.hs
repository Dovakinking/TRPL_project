module Main where

import Data.List (isInfixOf)
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import System.Exit (exitFailure)

import Regex.Glushkov
import Regex.Parser
import Regex.Tikz

data LangCase = LangCase
  { lcName :: String
  , lcRegex :: String
  , lcAccept :: [String]
  , lcReject :: [String]
  }

main :: IO ()
main = do
  let failures =
        concatMap checkLanguage languageCases ++
        checkParser ++
        checkDfaShape ++
        checkTikz
  if null failures
    then putStrLn "All glushkov-dfa tests passed."
    else do
      mapM_ putStrLn failures
      exitFailure

languageCases :: [LangCase]
languageCases =
  [ LangCase
      "classic suffix"
      "(a|b)*abb"
      ["abb", "aabb", "babb", "abababb"]
      ["", "ab", "abba", "aba"]
  , LangCase
      "empty alternative"
      "a|"
      ["", "a"]
      ["aa", "b"]
  , LangCase
      "one or more"
      "a+"
      ["a", "aa", "aaa"]
      ["", "b"]
  , LangCase
      "optional prefix"
      "a?b"
      ["b", "ab"]
      ["", "a", "abb"]
  , LangCase
      "epsilon escape"
      "\\e"
      [""]
      ["a"]
  , LangCase
      "empty-language escape"
      "\\0"
      []
      ["", "a"]
  , LangCase
      "escaped metacharacter"
      "\\*"
      ["*"]
      ["", "a"]
  , LangCase
      "escaped space"
      "a\\ b"
      ["a b"]
      ["ab", "a  b"]
  , LangCase
      "binary strings ending with 01"
      "(0|1)*01"
      ["01", "101", "00001", "11101"]
      ["", "0", "1", "10", "011"]
  , LangCase
      "toy identifier"
      "(a|b|c)(a|b|c|0|1)*"
      ["a", "b0", "c101", "abc01"]
      ["", "0", "1a", "d"]
  , LangCase
      "signed small integer"
      "(\\+|-)?(0|1|2)+"
      ["0", "12", "+20", "-102"]
      ["", "+", "-", "3", "1a"]
  , LangCase
      "decimal small number"
      "(0|1|2)+(.(0|1|2)+)?"
      ["0", "12", "1.2", "20.01"]
      ["", ".", "1.", ".1", "3.1"]
  , LangCase
      "http scheme"
      "http(s)?"
      ["http", "https"]
      ["", "htt", "httpss", "ftp"]
  , LangCase
      "keywords"
      "(if|else|while)"
      ["if", "else", "while"]
      ["", "iff", "whil", "for"]
  ]

checkLanguage :: LangCase -> [String]
checkLanguage c =
  case parseRegex (lcRegex c) of
    Left err -> [lcName c ++ ": parser rejected regex: " ++ err]
    Right ast ->
      let dfa = buildDFA True (buildGlushkov ast)
          missingAccepts =
            [ lcName c ++ ": expected to accept " ++ show input
            | input <- lcAccept c
            , not (runDFA dfa input)
            ]
          wrongAccepts =
            [ lcName c ++ ": expected to reject " ++ show input
            | input <- lcReject c
            , runDFA dfa input
            ]
      in missingAccepts ++ wrongAccepts

checkParser :: [String]
checkParser =
  [ "parser should reject " ++ show input
  | input <- ["a(", "*", "\\"]
  , isRight (parseRegex input)
  ] ++
  [ "parser should accept " ++ show input ++ ": " ++ err
  | input <- ["a|", "(ab|)", "\\e", "\\0", "\\*"]
  , Left err <- [parseRegex input]
  ]

checkDfaShape :: [String]
checkDfaShape =
  case parseRegex "a" of
    Left err -> ["shape: parser rejected simple regex: " ++ err]
    Right ast ->
      let gl = buildGlushkov ast
          completeDfa = buildDFA True gl
          partialDfa = buildDFA False gl
          completeSets = M.elems (dfaStateSets completeDfa)
          partialSets = M.elems (dfaStateSets partialDfa)
      in [ "complete DFA should contain the empty sink state"
         | not (S.empty `elem` completeSets)
         ] ++
         [ "partial DFA should omit the empty sink state"
         | S.empty `elem` partialSets
         ] ++
         [ "complete DFA should accept exactly the word \"a\" among short checks"
         | map (runDFA completeDfa) ["", "a", "aa"] /= [False, True, False]
         ]

checkTikz :: [String]
checkTikz =
  case parseRegex "(a|b)*abb" of
    Left err -> ["tikz: parser rejected example regex: " ++ err]
    Right ast ->
      let tex = standaloneDocument (tikzPicture (buildDFA False (buildGlushkov ast)))
          required =
            [ "\\documentclass[tikz,border=8pt]{standalone}"
            , "\\begin{tikzpicture}"
            , "% State meanings:"
            , "accepting"
            , "\\texttt{a}"
            , "\\texttt{b}"
            ]
      in [ "generated LaTeX does not contain " ++ show fragment
         | fragment <- required
         , not (fragment `isInfixOf` tex)
         ]

runDFA :: DFA -> String -> Bool
runDFA dfa input =
  let table = M.fromList
        [ ((trFrom tr, trSymbol tr), trTo tr)
        | tr <- dfaTransitions dfa
        ]
      step Nothing _ = Nothing
      step (Just q) c = M.lookup (q, c) table
      finalState = foldl step (Just (dfaStart dfa)) input
  in maybe False (`S.member` dfaAccepting dfa) finalState

isRight :: Either a b -> Bool
isRight (Right _) = True
isRight (Left _) = False
