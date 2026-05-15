module Regex.Tikz
  ( tikzPicture
  , standaloneDocument
  , stateComments
  ) where

import Data.List (intercalate, sort)
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Regex.Glushkov

-- | A complete standalone document around a TikZ picture.
standaloneDocument :: String -> String
standaloneDocument picture = unlines
  [ "\\documentclass[tikz,border=8pt]{standalone}"
  , "\\usepackage{amsmath}"
  , "\\usetikzlibrary{automata,positioning,arrows.meta}"
  , "\\begin{document}"
  , picture
  , "\\end{document}"
  ]

-- | TikZ code for the DFA diagram. It is intentionally simple and stable:
-- states are placed on a grid, and comments above the picture map q_i names
-- to subsets of Glushkov positions.
tikzPicture :: DFA -> String
tikzPicture dfa = unlines $
  stateComments dfa ++
  [ "\\begin{tikzpicture}[shorten >=1pt, on grid, auto, >=Stealth, node distance=2.8cm]" ] ++
  map nodeLine states ++
  [ ""
  , "\\path[->]"
  ] ++
  edgeLines ++
  [ ";"
  , "\\end{tikzpicture}"
  ]
  where
    states = dfaStates dfa
    grouped = groupTransitions (dfaTransitions dfa)
    edgeLines = map edgeLine grouped

    nodeLine q =
      let (x, y) = coords q
          attrs = intercalate "," $
            [ "state" ] ++
            [ "initial" | q == dfaStart dfa ] ++
            [ "accepting" | S.member q (dfaAccepting dfa) ]
      in "  \\node[" ++ attrs ++ "] (q" ++ show q ++ ") at (" ++ show x ++ "," ++ show y ++ ") {$q_{" ++ show q ++ "}$};"

    -- Put at most five states into one row. This keeps small examples readable
    -- and still works for larger expressions without running a layout engine.
    coords q =
      let perRow = 5 :: Int
          x = fromIntegral (q `mod` perRow) * (3.0 :: Double)
          y = negate (fromIntegral (q `div` perRow) * (2.4 :: Double))
      in (x, y)

    edgeLine ((fromQ, toQ), chars) =
      "  (q" ++ show fromQ ++ ") edge" ++ edgeOptions fromQ toQ ++
      " node {" ++ labelChars chars ++ "} (q" ++ show toQ ++ ")"

    edgeOptions fromQ toQ
      | fromQ == toQ = "[loop above]"
      | toQ > fromQ = "[bend left=14]"
      | otherwise = "[bend left=18]"

-- | State mapping comments included into generated LaTeX.
stateComments :: DFA -> [String]
stateComments dfa =
  [ "% State meanings:"
  ] ++ map comment (dfaStates dfa) ++
  [ "% Accepting states: " ++ showSet (S.toList (dfaAccepting dfa))
  , "% Complete with sink: " ++ show (dfaComplete dfa)
  ]
  where
    comment q =
      let posSet = M.findWithDefault S.empty q (dfaStateSets dfa)
          marks = concat
            [ if q == dfaStart dfa then " start" else ""
            , if S.member q (dfaAccepting dfa) then " accepting" else ""
            ]
      in "% q" ++ show q ++ " = " ++ formatPosSet posSet ++ marks

showSet :: [Int] -> String
showSet [] = "∅"
showSet xs = "{" ++ intercalate "," (map show xs) ++ "}"

groupTransitions :: [Transition Int] -> [((Int, Int), [Char])]
groupTransitions transitions =
  [ (key, sort (S.toList chars))
  | (key, chars) <- M.toList table
  ]
  where
    table = M.fromListWith S.union
      [ ((trFrom tr, trTo tr), S.singleton (trSymbol tr))
      | tr <- transitions
      ]

labelChars :: [Char] -> String
labelChars chars = intercalate ", " (map latexSymbol chars)

latexSymbol :: Char -> String
latexSymbol c = "\\texttt{" ++ latexChar c ++ "}"

latexChar :: Char -> String
latexChar c =
  case c of
    '#'  -> "\\#"
    '$'  -> "\\$"
    '%'  -> "\\%"
    '&'  -> "\\&"
    '_'  -> "\\_"
    '{'  -> "\\{"
    '}'  -> "\\}"
    '\\' -> "\\textbackslash{}"
    '^'  -> "\\textasciicircum{}"
    '~'  -> "\\textasciitilde{}"
    ' '  -> "\\textvisiblespace{}"
    _    -> [c]
