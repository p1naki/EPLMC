-- Acknowledgement: Malvin Gattinger

-- | Construct observation DFAs from numbered expression trees and provide
-- DFA products and witness extraction. Each DFA state is a set of
-- literal positions represented by a list; follow-position tables describe
-- which positions can occur next. The builder supports empty-language
-- subexpressions and reserves "#" as an end marker.
module Ob2DFA where

import qualified Data.Map as Map
import qualified Data.Set as Set
import Algorithm.Search (dfs)
import Data.List (find)
import qualified Data.List as List (foldl')
import ObExpr

-- | Numbered observation-expression tree used to construct a DFA.
-- The final Int in each constructor is that node's identifier.
data ObTree = EmptyLanguage Int             -- ^ Accept no word, including the empty word.
            | Epsilon Int                  -- ^ Accept the empty word.
            | Literal Event Int            -- ^ Match one named event.
            | Alternative ObTree ObTree Int -- ^ Choose either expression.
            | Concat ObTree ObTree Int      -- ^ Match the expressions in sequence.
            | Star ObTree Int              -- ^ Repeat zero or more times.
        deriving (Show, Eq)

-- | Shift every node identifier by the same offset. This keeps separately
-- constructed subtrees' identifiers distinct when they are combined.
reNumber :: ObTree ->  Int -> ObTree
reNumber (EmptyLanguage n) offset = EmptyLanguage (n + offset)
reNumber (Epsilon n) offset = Epsilon (n + offset)
reNumber (Literal c n) offset = Literal c (n + offset)
reNumber (Alternative t1 t2 n) offset = Alternative t1' t2' (n + offset)
    where t1' = reNumber t1 offset
          t2' = reNumber t2 offset
reNumber (Concat t1 t2 n) offset = Concat t1' t2' (n + offset)
    where t1' = reNumber t1 offset
          t2' = reNumber t2 offset
reNumber (Star t n) offset = Star t' (n + offset)
    where t' = reNumber t offset

-- | Return the node count and a tree numbered from offset + 1 to
-- offset + count, visiting children before their parent. The count excludes
-- the offset. ObDel becomes an EmptyLanguage leaf, which has an identifier
-- but contributes no literal position to the DFA.
-- For example, buildTreeHelper (ObLit "Bell") 4 returns (1, Literal "Bell" 5).
buildTreeHelper :: ObExpr -> Int -> (Int, ObTree)
buildTreeHelper ObDel n = (1, EmptyLanguage (n + 1))
buildTreeHelper ObEps n = (1, Epsilon (n + 1))
buildTreeHelper (ObLit c) n = (1, Literal c (n + 1))
buildTreeHelper (ObAlt r1 r2) n = (n1 + n2 + 1, reNumber sub_tree n)
    where (n1, t1) = buildTreeHelper r1 0
          (n2, t2) = buildTreeHelper r2 0
          t2' = reNumber t2 n1
          sub_tree = Alternative t1 t2' (n1 + n2 + 1)
buildTreeHelper (ObCat r1 r2) n = (n1 + n2 + 1, reNumber sub_tree n)
    where (n1, t1) = buildTreeHelper r1 0
          (n2, t2) = buildTreeHelper r2 0
          t2' = reNumber t2 n1
          sub_tree = Concat t1 t2' (n1 + n2 + 1)
buildTreeHelper (ObStar r) n = (n1 + 1, reNumber sub_tree n)
    where (n1, t1) = buildTreeHelper r 0
          sub_tree = Star t1 (n1 + 1)

-- | Number an observation expression from 1, with the root numbered last.
-- All constructors are handled, including nested ObDel expressions.
buildTree :: ObExpr -> ObTree
buildTree r = t
  where (_, t) = buildTreeHelper r 0

-- | Read the root identifier without traversing its children.
getNodeNumber :: ObTree -> Int
getNodeNumber (EmptyLanguage n) = n
getNodeNumber (Epsilon n) = n
getNodeNumber (Literal _ n) = n
getNodeNumber (Concat _ _ n) = n
getNodeNumber (Alternative _ _ n) = n
getNodeNumber (Star _ n) = n

-- | Record whether each subtree accepts the empty word. Node identifiers
-- must be unique. EmptyLanguage is false, while Epsilon and Star are true.
buildNullableHelper :: ObTree -> Map.Map Int Bool -> Map.Map Int Bool
buildNullableHelper (EmptyLanguage n) m = Map.insert n False m
buildNullableHelper (Epsilon n) m = Map.insert n True m
buildNullableHelper (Literal _ n) m = Map.insert n False m
buildNullableHelper (Alternative t1 t2 n) m = Map.insert n (b1 || b2) m2
    where m1 = buildNullableHelper t1 m
          m2 = buildNullableHelper t2 m1
          n1 = getNodeNumber t1
          n2 = getNodeNumber t2
          b1 = lookupNullable m2 n1
          b2 = lookupNullable m2 n2
buildNullableHelper (Concat t1 t2 n) m = Map.insert n (b1 && b2) m2
    where m1 = buildNullableHelper t1 m
          m2 = buildNullableHelper t2 m1
          n1 = getNodeNumber t1
          n2 = getNodeNumber t2
          b1 = lookupNullable m2 n1
          b2 = lookupNullable m2 n2
buildNullableHelper (Star t n) m = Map.insert n True m1
    where m1 = buildNullableHelper t m

buildNullable :: ObTree -> Map.Map Int Bool
buildNullable t = buildNullableHelper t Map.empty

-- | Record candidate starting literal positions using the tree's nullable
-- table. EmptyLanguage contributes none and, unlike Epsilon, cannot be
-- skipped to reach the next concatenated subtree.
buildFirstHelper :: ObTree -> Map.Map Int Bool -> Map.Map Int [Int] -> Map.Map Int [Int]
buildFirstHelper (EmptyLanguage n) _ m = Map.insert n [] m
buildFirstHelper (Epsilon n) _ m = Map.insert n [] m
buildFirstHelper (Literal _ n) _ m = Map.insert n [n] m
buildFirstHelper (Alternative t1 t2 n) nMap m = Map.insert n (f1 ++ f2) m2
    where m1 = buildFirstHelper t1 nMap m
          m2 = buildFirstHelper t2 nMap m1
          f1 = lookupFirst m2 (getNodeNumber t1)
          f2 = lookupFirst m2 (getNodeNumber t2)
buildFirstHelper (Concat t1 t2 n) nMap m = if (b1) then Map.insert n (f1 ++ f2) m2 else Map.insert n f1 m2
    where m1 = buildFirstHelper t1 nMap m
          m2 = buildFirstHelper t2 nMap m1
          f1 = lookupFirst m2 (getNodeNumber t1)
          f2 = lookupFirst m2 (getNodeNumber t2)
          b1 = lookupNullable nMap (getNodeNumber t1)
buildFirstHelper (Star t n) nMap m = Map.insert n f1 m1
    where m1 = buildFirstHelper t nMap m
          f1 = lookupFirst m1 (getNodeNumber t)

buildFirst :: ObTree -> Map.Map Int [Int]
buildFirst t = buildFirstHelper t (buildNullable t) Map.empty

-- | Record candidate ending literal positions using the tree's nullable
-- table. EmptyLanguage contributes none and cannot be skipped to reach
-- the preceding concatenated subtree.
buildLastHelper :: ObTree -> Map.Map Int Bool -> Map.Map Int [Int] -> Map.Map Int [Int]
buildLastHelper (EmptyLanguage n) _ m = Map.insert n [] m
buildLastHelper (Epsilon n) _ m = Map.insert n [] m
buildLastHelper (Literal _ n) _ m = Map.insert n [n] m
buildLastHelper (Alternative t1 t2 n) nMap m = Map.insert n (f1 ++ f2) m2
    where m1 = buildLastHelper t1 nMap m
          m2 = buildLastHelper t2 nMap m1
          f1 = lookupLast m2 (getNodeNumber t1)
          f2 = lookupLast m2 (getNodeNumber t2)
buildLastHelper (Concat t1 t2 n) nMap m = if (b2) then Map.insert n (f1 ++ f2) m2 else Map.insert n f2 m2
    where m1 = buildLastHelper t1 nMap m
          m2 = buildLastHelper t2 nMap m1
          f1 = lookupLast m2 (getNodeNumber t1)
          f2 = lookupLast m2 (getNodeNumber t2)
          b2 = lookupNullable nMap (getNodeNumber t2)
buildLastHelper (Star t n) nMap m = Map.insert n f1 m1
    where m1 = buildLastHelper t nMap m
          f1 = lookupLast m1 (getNodeNumber t)

buildLast :: ObTree -> Map.Map Int [Int]
buildLast t = buildLastHelper t (buildNullable t) Map.empty

-- | Add possible successors across concatenation boundaries and repetitions.
-- The first/last tables must describe this tree. Leaves, including
-- EmptyLanguage, introduce no follow edges of their own.
buildFollowHelper :: ObTree -> Map.Map Int [Int] -> Map.Map Int [Int] -> Map.Map Int [Int] -> Map.Map Int [Int]
buildFollowHelper (Concat t1 t2 _) firstPos lastPos followPos = updateMap followPos2 first2 last1
    where n1 = getNodeNumber t1
          n2 = getNodeNumber t2
          last1 = lookupLast lastPos n1
          first2 = lookupFirst firstPos n2
          followPos1 = buildFollowHelper t1 firstPos lastPos followPos
          followPos2 = buildFollowHelper t2 firstPos lastPos followPos1 
buildFollowHelper (Star t1 _) firstPos lastPos followPos = updateMap followPos1 first1 last1
    where n1 = getNodeNumber t1
          last1 = lookupLast lastPos n1
          first1 = lookupFirst firstPos n1
          followPos1 = buildFollowHelper t1 firstPos lastPos followPos
buildFollowHelper (Alternative t1 t2 _) firstPos lastPos followPos = followPos2
    where followPos1 = buildFollowHelper t1 firstPos lastPos followPos
          followPos2 = buildFollowHelper t2 firstPos lastPos followPos1
buildFollowHelper _ _ _ followPos = followPos

-- | Append the supplied successors to every listed position's entry.
-- Existing successors precede new ones. Duplicates are retained, including
-- repeated updates when a position occurs more than once in the input.
updateMap :: Map.Map Int [Int] -> [Int] -> [Int] -> Map.Map Int [Int]
updateMap followPos first positions = List.foldl' appendSuccessors followPos positions
    where appendSuccessors m position = Map.insertWith (flip (++)) position first m

buildFollow :: ObTree -> Map.Map Int [Int]
buildFollow t = buildFollowHelper t (buildFirst t) (buildLast t) Map.empty

-- | Collect literal positions by symbol, visiting left children first and
-- prepending each position to its symbol's existing list. EmptyLanguage and
-- Epsilon contribute no symbols.
buildSymbolMapHelper :: ObTree -> Map.Map Event [Int] -> Map.Map Event [Int]
buildSymbolMapHelper (Literal c n) m = Map.insertWith (++) c [n] m
buildSymbolMapHelper (Concat t1 t2 _) m = buildSymbolMapHelper t2 m1
    where m1 = buildSymbolMapHelper t1 m
buildSymbolMapHelper (Alternative t1 t2 _) m = buildSymbolMapHelper t2 m1
    where m1 = buildSymbolMapHelper t1 m
buildSymbolMapHelper (Star t _) m = buildSymbolMapHelper t m
buildSymbolMapHelper _ m = m

buildSymbolMap :: ObTree -> Map.Map Event [Int]
buildSymbolMap t = buildSymbolMapHelper t Map.empty

-- | Look up a symbol's positions; fail if the symbol is absent.
symbolMapLookup :: Map.Map Event [Int] -> Event -> [Int]
symbolMapLookup m c = case Map.lookup c m of
                      Just l -> l
                      Nothing -> error "symbolMapLookup: symbol not found"

-- | Keep positions belonging to the selected symbol, preserving their order
-- and any duplicates in the state supplied as the first argument.
findAllP_to_a :: [Int] -> [Int] -> [Int]
findAllP_to_a positions symbolPositions = filter (`elem` symbolPositions) positions

-- | Collect successors as an ascending, duplicate-free list. The empty list
-- represents the dead state. Missing follow-position entries contribute none.
getUnion_followPos :: [Int] -> Map.Map Int [Int] -> [Int]
getUnion_followPos xs m = (Set.toList . Set.fromList) (concat union)
    where union = getUnion_Helper xs m

-- | Retrieve each position's successors in input order, using [] when absent.
getUnion_Helper :: [Int] -> Map.Map Int [Int] -> [[Int]]
getUnion_Helper positions followPos = map (lookupFollow followPos) positions

-- | Test discovery using list equality. Callers must use a consistent ordering
-- of positions for lists that represent the same state.
isNewState :: [Int] -> [[Int]] -> Bool
isNewState = notElem

-- | Expand one state over the supplied alphabet. Return newly discovered
-- states and the accumulated transitions. New states and transitions are
-- prepended as symbols are visited, preserving the existing discovery order.
-- Every alphabet symbol must have an entry in the symbol map.
innerForLoop :: [Int] -> Map.Map Event [Int] -> Map.Map Int [Int] -> [Event] -> [[Int]] -> [Trans] -> ([[Int]], [Trans])
innerForLoop state symbolMap followPos symbols dStates dTrans = innerForLoopHelper state symbolMap followPos symbols dStates dTrans []

-- | Continue a single-state expansion from existing accumulators. Each symbol
-- adds a transition, even when its destination is already known or is empty.
-- A destination is added once across the known and newly discovered states.
innerForLoopHelper :: [Int] -> Map.Map Event [Int] -> Map.Map Int [Int] -> [Event] -> [[Int]] -> [Trans] -> [[Int]] -> ([[Int]], [Trans])
innerForLoopHelper state symbolMap followPos symbols dStates dTrans accStates =
    List.foldl' addTransition (accStates, dTrans) symbols
    where
      addTransition (newStates, transitions) symbol =
          (nextStates, (state, symbol, target) : transitions)
        where
          positions = findAllP_to_a state (symbolMapLookup symbolMap symbol)
          target = getUnion_followPos positions followPos
          nextStates = if isNewState target (dStates ++ newStates)
                       then target : newStates
                       else newStates

-- | Bookkeeping for exploration, separate from the DFA's position states.
-- Every pending state must already be known. For the normal construction,
-- both lists contain each state at most once, so each is expanded once.
data DfaBuildState = DfaBuildState
    { pendingDfaStates :: [[Int]] -- ^ States still awaiting expansion, in queue order.
    , knownDfaStates :: [[Int]]   -- ^ All discovered states, including pending ones.
    , dfaTransitions :: [Trans]  -- ^ Transitions accumulated by completed expansions.
    }

-- | Explore pending states while keeping queue, discovery, and transition
-- bookkeeping together. Newly discovered states are appended to both the
-- queue and known states in the order returned by innerForLoop.
-- Inputs must be finite and pending states must already be known.
outerWhileLoopHelper :: [[Int]] -> Map.Map Event [Int] -> Map.Map Int [Int] -> [Event] -> [[Int]] -> [Trans] -> ([[Int]], [Trans])
outerWhileLoopHelper states symbolMap followPos symbols dStates dTrans =
    explore DfaBuildState
        { pendingDfaStates = states
        , knownDfaStates = dStates
        , dfaTransitions = dTrans
        }
    where
      explore build = case pendingDfaStates build of
          [] -> (knownDfaStates build, dfaTransitions build)
          state : remaining ->
              let (newStates, newTrans) = innerForLoop state symbolMap followPos
                      symbols (knownDfaStates build) (dfaTransitions build)
              in explore DfaBuildState
                  { pendingDfaStates = remaining ++ newStates
                  , knownDfaStates = knownDfaStates build ++ newStates
                  , dfaTransitions = newTrans
                  }

-- | Begin exploration with no transitions; pending states must already be
-- included in the supplied known-state list.
outerWhileLoop :: [[Int]] -> Map.Map Event [Int] -> Map.Map Int [Int] -> [Event] -> [[Int]] -> ([[Int]], [Trans])
outerWhileLoop leftStates symbolMap followPos symbols dStates = outerWhileLoopHelper leftStates symbolMap followPos symbols dStates []

-- | Use the root's first positions as the start state. The map must contain
-- that root's identifier or lookupFirst raises an error.
getStartState :: ObTree -> Map.Map Int [Int] -> [Int]
getStartState t firstPos = lookupFirst firstPos (getNodeNumber t)

-- | Discover reachable position states from a single start state. Supply an
-- ascending, duplicate-free start state, as produced by buildTree/buildFirst,
-- so it compares consistently with subsequent successor states.
buildStates_Trans :: [Int] -> Map.Map Event [Int] -> Map.Map Int [Int] -> [Event] -> ([[Int]], [Trans])
buildStates_Trans startState symbolMap followPos symbols = outerWhileLoop [startState] symbolMap followPos symbols [startState]

-- | Select states containing the end-marker position, retaining state order.
getFinalStates :: [[Int]] -> Int -> [[Int]]
getFinalStates states n = [state | state <- states, n `elem` state]

-- | A source position state, consumed symbol, and destination position state.
type Trans = ([Int], Event, [Int])

-- | A DFA's start state, states, transitions, accepting states, and alphabet.
-- The empty position list denotes the dead state. Constructor arguments are
-- not checked for transition completeness or membership in the state list.
data ObDFA = ObD [Int] [[Int]] [Trans] [[Int]] [Event]

instance Show ObDFA where
    show = showDFA

-- | Augment an observation expression with "#", then discover its reachable
-- position states. Acceptance means the end-marker position is present.
-- The result includes marker transitions and any reachable dead state;
-- filterMark and eliminateDeads prune these while retaining the start state.
-- ObDel produces a rejecting start state with no accepting states, while
-- ObStar ObDel accepts the empty word. Nested empty-language expressions
-- use the same construction. "#" must not occur as an ordinary input literal.
buildDfa :: ObExpr -> ObDFA
buildDfa obX = ObD startState states trans finalStates symbols
    where auxObX     = obAugment obX
          obXTree    = buildTree auxObX
          firstPos   = buildFirst obXTree
          followPos  = buildFollow obXTree
          symbolMap  = buildSymbolMap obXTree
          symbols    = Map.keys symbolMap
          startState = getStartState obXTree firstPos
          (states, trans) = buildStates_Trans startState symbolMap followPos symbols
          finalStates = getFinalStates states ((getNodeNumber obXTree) - 1) 

midTripwhere :: ([Int],Event,[Int]) -> Event
midTripwhere (_,c,_) = c

fstTripwhere :: ([Int],Event,[Int]) -> [Int]
fstTripwhere (s1,_,_) = s1

lstTripwhere :: ([Int],Event,[Int]) -> [Int]
lstTripwhere (_,_,s2) = s2

-- | Return the first label between two states, or "#" when no edge matches.
-- This does not enumerate all labels when several symbols share endpoints;
-- productDFA pairs the transition tables directly for that reason.
returnLabel :: [Int] -> [Int] -> [Trans] -> Event
returnLabel u v transitions =
    case find (\(source,_,target) -> source == u && target == v) transitions of
        Just (_,symbol,_) -> symbol
        Nothing -> "#"

filterMark :: ObDFA -> ObDFA
filterMark (ObD start states trans final symbol) = ObD start states trans' final symbol'
    where symbol' = filter (/= "#") symbol
          trans'  = filter ((/= "#").midTripwhere) trans

-- | Remove the empty position state and its incident transitions, except
-- that an empty start state is retained as an isolated state. This keeps
-- the start in the state list for empty-language DFAs and subsequent graph
-- searches. DFAs built by buildDfa never mark the empty state as accepting.
eliminateDeads :: ObDFA -> ObDFA
eliminateDeads (ObD start states trans final symbol) = ObD start states' trans' final symbol
    where states' = filter (\state -> state /= [] || state == start) states
          trans' = filter ((/= []).lstTripwhere) $ filter ((/= []).fstTripwhere) trans 

reachableStates :: ObDFA -> [Int] -> [[Int]]
reachableStates (ObD _ _ trans _ _) s =  Set.toList $ Set.fromList (map (lstTripwhere) (filter ((== s).fstTripwhere) trans))

toGraph :: ObDFA -> Map.Map [Int] [[Int]]
toGraph fa@(ObD _ states _ _ _) = Map.fromList [(u,reachableStates fa u) | u <- states]

-- | Structural failures are distinct from a valid DFA with no accepting path.
-- MissingProductState is reported before renumbering can disguise a missing
-- mapping as the empty position state.
data DfaError = MissingStartState [Int]
              | MissingFinalState [Int]
              | MissingTransitionState [Int]
              | UnknownTransitionSymbol Event
              | ConflictingTransition [Int] Event
              | MissingPathEdge [Int] [Int]
              | MissingProductState ([Int],[Int])
    deriving (Eq,Show)

-- | Check finite DFA tables before searching. Partial transition tables are
-- permitted; conflicting destinations for the same state/symbol are not.
-- Duplicate identical transitions are harmless and remain accepted.
validateDFA :: ObDFA -> Either DfaError ()
validateDFA (ObD start states trans finals symbols) = do
    checkState MissingStartState start
    mapM_ (checkState MissingFinalState) finals
    mapM_ checkTransition trans
    mapM_ checkDeterminism (Map.toList destinations)
  where
    stateSet = Set.fromList states
    checkState failure state
        | state `Set.member` stateSet = Right ()
        | otherwise = Left (failure state)
    checkTransition (source, symbol, target) = do
        checkState MissingTransitionState source
        checkState MissingTransitionState target
        if symbol `elem` symbols then Right ()
        else Left (UnknownTransitionSymbol symbol)
    destinations = Map.fromListWith Set.union
        [ ((source,symbol), Set.singleton target) | (source,symbol,target) <- trans ]
    checkDeterminism ((source,symbol), targets)
        | Set.size targets > 1 = Left (ConflictingTransition source symbol)
        | otherwise = Right ()

-- | Validate before the existing depth-first search. Paths exclude their
-- start state; Just [] means the start already accepts. Successor ordering
-- remains the ascending state order supplied by toGraph.
findPathChecked :: ObDFA -> Either DfaError (Maybe [[Int]])
findPathChecked fa@(ObD start _ _ finals _) = do
    validateDFA fa
    let graph = toGraph fa
    Right (dfs (\state -> Map.findWithDefault [] state graph) (`elem` finals) start)

-- | Compatibility boundary for older partial APIs. New callers should retain
-- Either results instead of converting structural failures to exceptions.
requireDfaResult :: String -> Either DfaError a -> a
requireDfaResult context result = case result of
    Left failure -> error (context ++ ": " ++ show failure)
    Right value -> value

-- | Legacy path API; malformed automata raise a descriptive error.
findPath :: ObDFA -> Maybe [[Int]]
findPath = requireDfaResult "findPath" . findPathChecked

-- | Legacy projection that conflates no path and an empty path. New witness
-- consumers should use findWitness to retain the distinction.
extractPath :: Maybe [[Int]] -> [[Int]]
extractPath path = case path of
                   Just p -> p
                   Nothing -> []

returnT :: ObDFA -> [Trans]
returnT (ObD _ _ t _ _) = t

-- | Spell a path using the first matching edge label for each step. The path
-- excludes the start state. A missing edge is an error, while an empty path
-- successfully spells the empty word.
pathWitness :: [Int] -> [[Int]] -> [Trans] -> Either DfaError ObservationWord
pathWitness start path trans = mapM edgeLabel (zip (start:path) path)
  where
    edgeLabel (source,target) =
        case find (\(u,_,v) -> u == source && v == target) trans of
            Just (_,symbol,_) -> Right symbol
            Nothing -> Left (MissingPathEdge source target)

-- | Legacy path spelling API; use pathWitness for structured failures.
findString :: [Int] -> [[Int]] -> [Trans] -> ObservationWord
findString start path trans = requireDfaResult "findString" (pathWitness start path trans)

-- | Legacy single-edge spelling API; fail if no such edge exists.
findChar :: [Int] -> [Int] -> [Trans] -> ObservationWord
findChar source target trans = findString source [target] trans

-- | Find one accepted word using the existing depth-first traversal.
-- Left reports an invalid DFA; Right Nothing means no word is accepted;
-- Right (Just []) is a valid empty-word witness. No minimum-length guarantee
-- is made. For observation words, remove "#" transitions with filterMark.
findWitness :: ObDFA -> Either DfaError (Maybe ObservationWord)
findWitness fa@(ObD start _ trans _ _) = do
    path <- findPathChecked fa
    case path of
        Nothing -> Right Nothing
        Just steps -> Just <$> pathWitness start steps trans

-- | Compatibility API that still represents no witness as []. Evaluation
-- uses findWitness instead so a genuine empty-word witness is retained.
findStringDFA :: ObDFA -> ObservationWord
findStringDFA = maybe [] id . requireDfaResult "findStringDFA" . findWitness

findPartitions :: ObDFA -> [ObDFA]
findPartitions fa@(ObD start states trans final symbol) = [ObD start states trans [final'] symbol | final' <- filter (not.( `elem` final)) states ] ++ [fa]

printDfa :: ObDFA -> IO()
printDfa (ObD startState states trans finalStates symbols) =
  putStr ("Initial State: \n" ++ (show startState) ++ "\n\n" ++
      "States : \n" ++ (showStates states) ++ "\n\n" ++
      "Moves: \n" ++ (showMoves trans) ++ "\n\n" ++
      "Final States: \n" ++ (showStates finalStates) ++ "\n" ++
      "Symbols: \n" ++ show symbols)

showDFA :: ObDFA -> String
showDFA (ObD startState states trans finalStates symbols) =
  "Initial State: \n" ++ (show startState) ++ "\n\n" ++
  "States : \n" ++ (showStates states) ++ "\n\n" ++
  "Moves: \n" ++ (showMoves trans) ++ "\n\n" ++
  "Final States: \n" ++ (showStates finalStates) ++ "\n" ++
  "Symbols: \n" ++ show symbols


showStates :: [[Int]] -> String
showStates (x:xs) = (show x) ++ "\n" ++ showStates(xs)
showStates [] = []

showMoves :: [([Int], Event, [Int])] -> String
showMoves ((state, c, finalState):xs) =
  ((show state) ++ " on " ++ c ++ " = " ++ (show finalState) ++ "\n") ++ (showMoves xs)
showMoves [] = []

lookupNullable :: Map.Map Int Bool -> Int -> Bool
lookupNullable m n = case (Map.lookup n m) of
                     Just b -> b
                     Nothing -> error "helper: key not found for nullable"

lookupFirst :: Map.Map Int [Int] -> Int -> [Int]
lookupFirst m n = case (Map.lookup n m) of
                  Just l -> l
                  Nothing -> error "helper: key not found for first"

lookupLast :: Map.Map Int [Int] -> Int -> [Int]
lookupLast m n = case (Map.lookup n m) of
                 Just l -> l
                 Nothing -> error "helper: key not found for last"

lookupFollow :: Map.Map Int [Int] -> Int -> [Int]
lookupFollow m n = case (Map.lookup n m) of
                   Just l -> l
                   Nothing -> []

reNumberKeys :: Map.Map Int a -> Int -> Map.Map Int a
reNumberKeys m n = Map.mapKeys (\k -> k + n) m

reNumberKV :: Map.Map Int [Int] -> Int -> Map.Map Int [Int]
reNumberKV m n = Map.map (\v -> map (\x -> x + n) v) (reNumberKeys m n)

mapUnion :: Map.Map Int a -> Map.Map Int a -> Map.Map Int a
mapUnion m1 m2 = Map.union m1 m2

prettyPrintList :: Show a => [a] -> String
prettyPrintList [] = []
prettyPrintList(x:xs) = show(x) ++ ['\n'] ++ (prettyPrintList xs)

-- | A transition between pairs of component states, consuming one symbol
-- in both component DFAs.
type PdTrans = (([Int],[Int]), Event, ([Int],[Int]))

-- | Product start state, states, transitions, accepting states, and alphabet.
-- Each product state retains both component position lists until convertDFA
-- assigns a single identifier to it.
data PdDFA = PdD ([Int],[Int]) [([Int],[Int])] [PdTrans] [([Int],[Int])] [Event] deriving Show

-- | Pair every transition with transitions carrying the same symbol in the
-- other DFA. Distinct symbols sharing source and destination states remain
-- separate transitions; "#" marker transitions are excluded.
-- Transition order follows the first input table, then the second.
-- Inputs must have deterministic transitions whose endpoints are listed
-- states. Missing transitions produce no product edge.
-- The existing conventions are preserved: states form the full Cartesian
-- product, acceptance requires either component to accept, and the alphabet
-- is the union of the input alphabets.
productDFA :: ObDFA -> ObDFA -> PdDFA
productDFA (ObD s1 sts1 t1 f1 sym1) (ObD s2 sts2 t2 f2 sym2) = PdD s3 sts3 t3 f3 sym3
    where s3   = (s1,s2)
          sts3 = [(u,v) | u <- sts1, v <- sts2]
          t3   = [ ((u1,u2), symbol1, (v1,v2))
                 | (u1,symbol1,v1) <- t1
                 , symbol1 /= "#"
                 , (u2,symbol2,v2) <- t2
                 , symbol1 == symbol2
                 ]
          f3   = Set.toList ((Set.fromList (filter ((`elem` f1).fst) sts3))
                          `Set.union`
                          ((Set.fromList (filter ((`elem` f2).snd) sts3))))
          sym3 = Set.toList ((Set.fromList sym1) `Set.union` (Set.fromList sym2)) 

buildStateMap :: PdDFA -> Map.Map ([Int],[Int]) [Int]
buildStateMap (PdD _ states _ _ _) = Map.fromList $ zip states (map (func) [1.. length states])
    where func i = [i]

-- | Legacy extraction of a required state identifier. Missing mappings now
-- fail explicitly rather than becoming the dead state; checked conversion
-- uses lookupProductState, which also reports the missing key.
extractVal :: Maybe [Int] -> [Int]
extractVal t = case t of
               Just a -> a
               Nothing -> error "extractVal: missing state identifier"

-- | Look up a required product state without inventing a dead-state mapping.
lookupProductState :: Map.Map ([Int],[Int]) [Int] -> ([Int],[Int]) -> Either DfaError [Int]
lookupProductState tupleMap state = case Map.lookup state tupleMap of
    Nothing -> Left (MissingProductState state)
    Just identifier -> Right identifier

-- | Renumber both transition endpoints, preserving the consumed symbol.
convertTransChecked :: PdTrans -> Map.Map ([Int],[Int]) [Int] -> Either DfaError Trans
convertTransChecked (source,symbol,target) tupleMap = do
    source' <- lookupProductState tupleMap source
    target' <- lookupProductState tupleMap target
    Right (source',symbol,target')

-- | Legacy wrapper around convertTransChecked.
convertTrans :: PdTrans -> Map.Map ([Int],[Int]) [Int] -> Trans
convertTrans trans tupleMap = requireDfaResult "convertTrans" (convertTransChecked trans tupleMap)

-- | Renumber a product and validate its DFA tables. Any reference absent
-- from the product's state list is reported before graph construction.
convertDFAChecked :: PdDFA -> Either DfaError ObDFA
convertDFAChecked pdfa@(PdD start states trans finals symbols) = do
    let tupleMap = buildStateMap pdfa
    start' <- lookupProductState tupleMap start
    states' <- mapM (lookupProductState tupleMap) states
    trans' <- mapM (`convertTransChecked` tupleMap) trans
    finals' <- mapM (lookupProductState tupleMap) finals
    let result = ObD start' states' trans' finals' symbols
    validateDFA result
    Right result

-- | Legacy wrapper around convertDFAChecked.
convertDFA :: PdDFA -> ObDFA
convertDFA = requireDfaResult "convertDFA" . convertDFAChecked

-- | Validate both inputs before taking the existing synchronous product.
-- The product's disjunctive acceptance convention is unchanged.
convertProductChecked :: ObDFA -> ObDFA -> Either DfaError ObDFA
convertProductChecked left right = do
    validateDFA left
    validateDFA right
    convertDFAChecked (productDFA left right)

-- | Legacy wrapper around convertProductChecked.
convertProduct :: ObDFA -> ObDFA -> ObDFA
convertProduct left right = requireDfaResult "convertProduct" (convertProductChecked left right)
