module Main where

import Data.List (intercalate)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

import Regex.Glushkov
import Regex.Parser
import Regex.Tikz

-- Command-line options are intentionally small. The executable prints LaTeX to
-- stdout, so it is easy to redirect the result to a .tex file.
data Options = Options
  { optComplete :: Bool
  , optSnippet :: Bool
  , optHelp :: Bool
  , optRegex :: Maybe String
  } deriving (Eq, Show)

defaultOptions :: Options
defaultOptions = Options
  { optComplete = True
  , optSnippet = False
  , optHelp = False
  , optRegex = Nothing
  }

main :: IO ()
main = do
  args <- getArgs
  case parseArgs args of
    Left err -> do
      hPutStrLn stderr err
      hPutStrLn stderr "Run with --help to see usage."
      exitFailure
    Right opts
      | optHelp opts -> putStrLn helpText
      | otherwise -> run opts

run :: Options -> IO ()
run opts = do
  input <- case optRegex opts of
    Just r -> pure r
    Nothing -> getContents
  case parseRegex input of
    Left err -> do
      hPutStrLn stderr ("Parse error: " ++ err)
      exitFailure
    Right ast -> do
      let gl = buildGlushkov ast
          dfa = buildDFA (optComplete opts) gl
          picture = tikzPicture dfa
      putStr $ if optSnippet opts then picture else standaloneDocument picture

parseArgs :: [String] -> Either String Options
parseArgs = go defaultOptions []
  where
    go opts pieces [] =
      Right opts { optRegex = if null pieces then Nothing else Just (intercalate " " (reverse pieces)) }
    go opts pieces (arg : rest) =
      case arg of
        "--help" -> go opts { optHelp = True } pieces rest
        "-h" -> go opts { optHelp = True } pieces rest
        "--complete" -> go opts { optComplete = True } pieces rest
        "--partial" -> go opts { optComplete = False } pieces rest
        "--snippet" -> go opts { optSnippet = True } pieces rest
        "--standalone" -> go opts { optSnippet = False } pieces rest
        "--" -> Right opts { optRegex = Just (unwords (reverse pieces ++ rest)) }
        _
          | take 2 arg == "--" -> Left ("Unknown option: " ++ arg)
          | otherwise -> go opts (arg : pieces) rest

helpText :: String
helpText = unlines
  [ "glushkov-dfa - build a DFA from a regular expression and print TikZ/LaTeX"
  , ""
  , "Usage:"
  , "  glushkov-dfa [--complete|--partial] [--standalone|--snippet] REGEX"
  , "  echo REGEX | glushkov-dfa [options]"
  , ""
  , "Options:"
  , "  --complete    include an empty-set sink state for missing transitions (default)"
  , "  --partial     omit missing transitions from the diagram"
  , "  --standalone  print a standalone LaTeX document (default)"
  , "  --snippet     print only the tikzpicture environment"
  , "  -h, --help    show this help"
  , ""
  , grammarHelp
  , "Example:"
  , "  cabal run glushkov-dfa -- --partial \"(a|b)*abb\" > dfa.tex"
  ]
