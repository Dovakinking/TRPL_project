module Regex.Glushkov
  ( Pos
  , Transition(..)
  , Glushkov(..)
  , DFA(..)
  , buildGlushkov
  , buildDFA
  , formatPosSet
  ) where

import Data.List (sortOn)
import Data.Maybe (fromMaybe)
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Regex.AST

type Pos = Int

-- | Generic labelled transition.
data Transition state = Transition
  { trFrom :: state
  , trSymbol :: Char
  , trTo :: state
  } deriving (Eq, Ord, Show)

-- | All information produced by the Glushkov analysis of a marked regexp.
data Glushkov = Glushkov
  { glNullable :: Bool
  , glFirst :: S.Set Pos
  , glLast :: S.Set Pos
  , glFollow :: M.Map Pos (S.Set Pos)
  , glLabels :: M.Map Pos Char
  , glAlphabet :: S.Set Char
  , glNfaFinals :: S.Set Pos
  , glNfaTransitions :: [Transition Pos]
  } deriving (Eq, Show)

-- | Deterministic automaton obtained by subset construction over the
-- Glushkov position automaton. Each DFA state is stored as a set of NFA states
-- (positions). Position 0 is the artificial initial state.
data DFA = DFA
  { dfaStates :: [Int]
  , dfaStart :: Int
  , dfaAccepting :: S.Set Int
  , dfaTransitions :: [Transition Int]
  , dfaAlphabet :: S.Set Char
  , dfaStateSets :: M.Map Int (S.Set Pos)
  , dfaComplete :: Bool
  } deriving (Eq, Show)

data MarkedRegex
  = MEmpty
  | MEps
  | MSym Pos Char
  | MAlt MarkedRegex MarkedRegex
  | MSeq MarkedRegex MarkedRegex
  | MStar MarkedRegex
  | MPlus MarkedRegex
  | MOpt MarkedRegex
  deriving (Eq, Show)

data Attr = Attr
  { aNullable :: Bool
  , aFirst :: S.Set Pos
  , aLast :: S.Set Pos
  , aFollow :: M.Map Pos (S.Set Pos)
  } deriving (Eq, Show)

-- | Number each occurrence of an alphabet symbol and compute First, Last,
-- Follow and nullable attributes. The resulting NFA has states 0..n and no
-- epsilon-transitions.
buildGlushkov :: Regex -> Glushkov
buildGlushkov r =
  let (marked, _, labels) = markRegex 1 r
      attrs = computeAttrs marked
      follow = ensureFollowKeys (M.keys labels) (aFollow attrs)
      alphabet = S.fromList (M.elems labels)
      nfaFinals = if aNullable attrs
                    then S.insert 0 (aLast attrs)
                    else aLast attrs
      nfaTransitions = buildNfaTransitions (aFirst attrs) follow labels
  in Glushkov
      { glNullable = aNullable attrs
      , glFirst = aFirst attrs
      , glLast = aLast attrs
      , glFollow = follow
      , glLabels = labels
      , glAlphabet = alphabet
      , glNfaFinals = nfaFinals
      , glNfaTransitions = nfaTransitions
      }

-- | Build a DFA from the Glushkov NFA. If the first argument is True, missing
-- transitions go to the empty-set sink state; otherwise they are omitted in the
-- output diagram, producing a compact partial deterministic automaton.
buildDFA :: Bool -> Glushkov -> DFA
buildDFA complete g =
  let startSet = S.singleton 0
      alphabet = S.toList (glAlphabet g)
      initialSeen = M.singleton startSet 0
      (seen, transitions) = bfs alphabet initialSeen [startSet] []
      stateSets = M.fromList [ (i, st) | (st, i) <- M.toList seen ]
      states = [0 .. M.size stateSets - 1]
      accepting = S.fromList
        [ i
        | (i, st) <- M.toList stateSets
        , isAccepting st
        ]
  in DFA
      { dfaStates = states
      , dfaStart = 0
      , dfaAccepting = accepting
      , dfaTransitions = sortOn transitionKey transitions
      , dfaAlphabet = glAlphabet g
      , dfaStateSets = stateSets
      , dfaComplete = complete
      }
  where
    transitionKey t = (trFrom t, trSymbol t, trTo t)

    isAccepting st =
      (glNullable g && S.member 0 st) || not (S.null (S.intersection st (glLast g)))

    bfs :: [Char]
        -> M.Map (S.Set Pos) Int
        -> [S.Set Pos]
        -> [Transition Int]
        -> (M.Map (S.Set Pos) Int, [Transition Int])
    bfs _ seen [] acc = (seen, acc)
    bfs alphabet seen (st : queue) acc =
      let sid = seen M.! st
          rawMoves = [ (c, dfaStep g st c) | c <- alphabet ]
          moves = if complete then rawMoves else filter (not . S.null . snd) rawMoves
          (seen', queue', acc') = foldl' (addMove sid) (seen, queue, acc) moves
      in bfs alphabet seen' queue' acc'

    addMove :: Int
            -> (M.Map (S.Set Pos) Int, [S.Set Pos], [Transition Int])
            -> (Char, S.Set Pos)
            -> (M.Map (S.Set Pos) Int, [S.Set Pos], [Transition Int])
    addMove sid (seen, queue, acc) (c, target) =
      let (tid, seen', queue') =
            case M.lookup target seen of
              Just existing -> (existing, seen, queue)
              Nothing ->
                let newId = M.size seen
                in (newId, M.insert target newId seen, queue ++ [target])
          tr = Transition sid c tid
      in (seen', queue', tr : acc)

-- | One DFA transition. A set stores positions of symbols that could be the
-- last consumed symbols after the current input prefix. State {0} means that
-- no input has been consumed yet.
dfaStep :: Glushkov -> S.Set Pos -> Char -> S.Set Pos
dfaStep g active c =
  let fromStart =
        if S.member 0 active
          then positionsWithLabel c (glFirst g) (glLabels g)
          else S.empty
      fromFollow = S.unions
        [ positionsWithLabel c (followOf p) (glLabels g)
        | p <- S.toList active
        , p /= 0
        ]
  in S.union fromStart fromFollow
  where
    followOf p = fromMaybe S.empty (M.lookup p (glFollow g))

positionsWithLabel :: Char -> S.Set Pos -> M.Map Pos Char -> S.Set Pos
positionsWithLabel c positions labels =
  S.filter (\p -> M.lookup p labels == Just c) positions

buildNfaTransitions :: S.Set Pos
                    -> M.Map Pos (S.Set Pos)
                    -> M.Map Pos Char
                    -> [Transition Pos]
buildNfaTransitions first follow labels =
  let startTransitions =
        [ Transition 0 (labelOf p) p
        | p <- S.toList first
        ]
      internalTransitions =
        [ Transition p (labelOf q) q
        | (p, qs) <- M.toList follow
        , q <- S.toList qs
        ]
  in sortOn transitionKey (startTransitions ++ internalTransitions)
  where
    transitionKey t = (trFrom t, trSymbol t, trTo t)
    labelOf p = fromMaybe (error "missing label for position") (M.lookup p labels)

ensureFollowKeys :: [Pos] -> M.Map Pos (S.Set Pos) -> M.Map Pos (S.Set Pos)
ensureFollowKeys ps follow =
  foldl' (\m p -> M.insertWith S.union p S.empty m) follow ps

markRegex :: Pos -> Regex -> (MarkedRegex, Pos, M.Map Pos Char)
markRegex next Empty = (MEmpty, next, M.empty)
markRegex next Eps = (MEps, next, M.empty)
markRegex next (Sym c) = (MSym next c, next + 1, M.singleton next c)
markRegex next (Alt a b) = markBinary MAlt next a b
markRegex next (Seq a b) = markBinary MSeq next a b
markRegex next (Star r) = markUnary MStar next r
markRegex next (Plus r) = markUnary MPlus next r
markRegex next (Opt r) = markUnary MOpt next r

markBinary :: (MarkedRegex -> MarkedRegex -> MarkedRegex)
           -> Pos
           -> Regex
           -> Regex
           -> (MarkedRegex, Pos, M.Map Pos Char)
markBinary ctor next a b =
  let (a', nextA, labelsA) = markRegex next a
      (b', nextB, labelsB) = markRegex nextA b
  in (ctor a' b', nextB, M.union labelsA labelsB)

markUnary :: (MarkedRegex -> MarkedRegex)
          -> Pos
          -> Regex
          -> (MarkedRegex, Pos, M.Map Pos Char)
markUnary ctor next r =
  let (r', next', labels) = markRegex next r
  in (ctor r', next', labels)

computeAttrs :: MarkedRegex -> Attr
computeAttrs MEmpty = Attr False S.empty S.empty M.empty
computeAttrs MEps = Attr True S.empty S.empty M.empty
computeAttrs (MSym p _) = Attr False (S.singleton p) (S.singleton p) M.empty
computeAttrs (MAlt a b) =
  let aa = computeAttrs a
      bb = computeAttrs b
  in Attr
      { aNullable = aNullable aa || aNullable bb
      , aFirst = S.union (aFirst aa) (aFirst bb)
      , aLast = S.union (aLast aa) (aLast bb)
      , aFollow = unionFollow (aFollow aa) (aFollow bb)
      }
computeAttrs (MSeq a b) =
  let aa = computeAttrs a
      bb = computeAttrs b
      followBase = unionFollow (aFollow aa) (aFollow bb)
      followSeq = addFollowEdges (aLast aa) (aFirst bb) followBase
  in Attr
      { aNullable = aNullable aa && aNullable bb
      , aFirst = if aNullable aa
                   then S.union (aFirst aa) (aFirst bb)
                   else aFirst aa
      , aLast = if aNullable bb
                  then S.union (aLast aa) (aLast bb)
                  else aLast bb
      , aFollow = followSeq
      }
computeAttrs (MStar r) =
  let ar = computeAttrs r
      followStar = addFollowEdges (aLast ar) (aFirst ar) (aFollow ar)
  in Attr
      { aNullable = True
      , aFirst = aFirst ar
      , aLast = aLast ar
      , aFollow = followStar
      }
computeAttrs (MPlus r) =
  let ar = computeAttrs r
      followPlus = addFollowEdges (aLast ar) (aFirst ar) (aFollow ar)
  in Attr
      { aNullable = aNullable ar
      , aFirst = aFirst ar
      , aLast = aLast ar
      , aFollow = followPlus
      }
computeAttrs (MOpt r) =
  let ar = computeAttrs r
  in Attr
      { aNullable = True
      , aFirst = aFirst ar
      , aLast = aLast ar
      , aFollow = aFollow ar
      }

unionFollow :: M.Map Pos (S.Set Pos) -> M.Map Pos (S.Set Pos) -> M.Map Pos (S.Set Pos)
unionFollow = M.unionWith S.union

addFollowEdges :: S.Set Pos -> S.Set Pos -> M.Map Pos (S.Set Pos) -> M.Map Pos (S.Set Pos)
addFollowEdges fromPositions toPositions follow =
  S.foldl' (\m p -> M.insertWith S.union p toPositions m) follow fromPositions

formatPosSet :: S.Set Pos -> String
formatPosSet s
  | S.null s = "∅"
  | otherwise = "{" ++ comma (map show (S.toList s)) ++ "}"
  where
    comma [] = ""
    comma [x] = x
    comma (x : xs) = x ++ "," ++ comma xs
