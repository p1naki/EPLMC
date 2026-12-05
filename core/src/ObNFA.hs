-- | Thompson epsilon-NFAs for observation expressions. Compilation builds
-- one graph; consuming observations changes only an epsilon-closed set of
-- active states. No powerset automaton is built eagerly. This maintained
-- implementation is independent of the historical modules in archive/.
module ObNFA
    ( NFA, NFAState, nfaBackend
    , nfaStates, nfaStateMembers, nfaFinalState, nfaTransitions
    ) where

import Data.List (foldl')
import qualified Data.IntMap.Strict as IntMap
import qualified Data.IntSet as IntSet
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import ObExpr (ObExpr(..), Event)
import Observation (ObservationBackend(..))

-- | Immutable transition tables and the states from which acceptance is
-- possible. Constructors are hidden to preserve the compiled invariants.
data NFA = NFA
    { nfaStart :: Int
    , nfaFinal :: Int
    , epsilonEdges :: IntMap.IntMap IntSet.IntSet
    , letterEdges :: IntMap.IntMap (Map.Map Event IntSet.IntSet)
    , productiveStates :: IntSet.IntSet
    , nfaAlphabet :: [Event]
    }

-- | An epsilon-closed set restricted to productive states. The empty set
-- represents the empty language, including nonempty graph regions from
-- which no final state is reachable. Equality is a sound, possibly finer
-- than necessary, comparison of residuals of the SAME compiled machine.
newtype NFAState = NFAState IntSet.IntSet
    deriving (Eq, Ord, Show)

-- | List the states from which the final state can still be reached.
-- The symbolic evaluator uses one Boolean variable for each of these states.
nfaStates :: NFA -> [Int]
nfaStates = IntSet.toAscList . productiveStates

-- | Read the active states of a residual without exposing its constructor.
nfaStateMembers :: NFAState -> [Int]
nfaStateMembers (NFAState states) = IntSet.toAscList states

-- | Return the accepting state. A residual accepts the empty word exactly
-- when this state is active.
nfaFinalState :: NFA -> Int
nfaFinalState = nfaFinal

-- | Return moves for one complete event label, including epsilon moves after
-- that event. All endpoints belong to 'nfaStates'. For an active set already
-- closed under epsilon moves, the union of these moves gives the same next
-- set as the explicit backend. An unknown label gives no moves.
nfaTransitions :: NFA -> Event -> [(Int, Int)]
nfaTransitions machine symbol =
    [(source, target)
    | source <- nfaStates machine
    , target <- nfaStateMembers (stepNFA machine (NFAState (IntSet.singleton source)) symbol)]

-- | Initial backend for the explicit evaluator. All expression constructors
-- are supported, including empty language, epsilon and nested empty branches.
-- Every event name is an ordinary symbol here; there is no reserved end marker.
nfaBackend :: ObservationBackend NFA NFAState
nfaBackend = ObservationBackend
    { compileLanguage = compileNFA
    , initialState = \machine -> close machine (IntSet.singleton (nfaStart machine))
    , advance = stepNFA
    , acceptsEmpty = \machine (NFAState states) -> nfaFinal machine `IntSet.member` states
    , isEmpty = \_ (NFAState states) -> IntSet.null states
    , alphabet = nfaAlphabet
    }

-- | Temporary construction edges. State identifiers are allocated globally,
-- so composition never relies on guessed numbering or renumbering fragments.
data Edge = EpsilonEdge Int Int | LetterEdge Int Event Int

-- | Return entry, exit, next unused identifier, and accumulated edges.
-- Empty language has disconnected endpoints; epsilon connects them without
-- consuming an event. The accumulator avoids repeated graph copying.
fragment :: ObExpr -> Int -> [Edge] -> (Int, Int, Int, [Edge])
fragment ObDel fresh edges = (fresh, fresh + 1, fresh + 2, edges)
fragment ObEps fresh edges =
    (fresh, fresh + 1, fresh + 2, EpsilonEdge fresh (fresh + 1) : edges)
fragment (ObLit symbol) fresh edges =
    (fresh, fresh + 1, fresh + 2, LetterEdge fresh symbol (fresh + 1) : edges)
fragment (ObAlt left right) fresh edges = (fresh, fresh + 1, next, joined)
  where
    (leftStart, leftEnd, middle, edges1) = fragment left (fresh + 2) edges
    (rightStart, rightEnd, next, edges2) = fragment right middle edges1
    joined = EpsilonEdge fresh leftStart : EpsilonEdge fresh rightStart
           : EpsilonEdge leftEnd (fresh + 1) : EpsilonEdge rightEnd (fresh + 1) : edges2
fragment (ObCat left right) fresh edges = (leftStart, rightEnd, next, joined)
  where
    (leftStart, leftEnd, middle, edges1) = fragment left fresh edges
    (rightStart, rightEnd, next, edges2) = fragment right middle edges1
    joined = EpsilonEdge leftEnd rightStart : edges2
fragment (ObStar expression) fresh edges = (fresh, fresh + 1, next, joined)
  where
    (innerStart, innerEnd, next, edges1) = fragment expression (fresh + 2) edges
    joined = EpsilonEdge fresh (fresh + 1) : EpsilonEdge fresh innerStart
           : EpsilonEdge innerEnd innerStart : EpsilonEdge innerEnd (fresh + 1) : edges1

-- | Build epsilon, labelled, and reverse adjacency tables. Reverse reachability
-- computes exact language liveness, rather than testing a simplified regex.
compileNFA :: ObExpr -> NFA
compileNFA expression = NFA start final eps letters live symbols
  where
    (start, final, _, edges) = fragment expression 0 []
    eps = IntMap.fromListWith IntSet.union
        [(source, IntSet.singleton target) | EpsilonEdge source target <- edges]
    letters = IntMap.fromListWith (Map.unionWith IntSet.union)
        [(source, Map.singleton symbol (IntSet.singleton target))
        | LetterEdge source symbol target <- edges]
    backwards = IntMap.fromListWith IntSet.union (map reverseEdge edges)
    reverseEdge (EpsilonEdge source target) = (target, IntSet.singleton source)
    reverseEdge (LetterEdge source _ target) = (target, IntSet.singleton source)
    live = reachable backwards (IntSet.singleton final)
    symbols = Set.toAscList (Set.fromList [symbol | LetterEdge _ symbol _ <- edges])

-- | Reach a fixed point in a finite graph, expanding each discovered node once.
-- Used both for epsilon closure and for reverse reachability from final states.
reachable :: IntMap.IntMap IntSet.IntSet -> IntSet.IntSet -> IntSet.IntSet
reachable edges seeds = visit seeds (IntSet.toList seeds)
  where
    visit seen [] = seen
    visit seen (state : pending) = visit (seen `IntSet.union` new) (IntSet.toList new ++ pending)
      where new = IntMap.findWithDefault IntSet.empty state edges `IntSet.difference` seen

-- | Canonicalize a residual set. Removing unproductive states preserves its
-- language and makes emptiness a constant-time set test after each step.
close :: NFA -> IntSet.IntSet -> NFAState
close machine states = NFAState
    (reachable (epsilonEdges machine) states `IntSet.intersection` productiveStates machine)

-- | Advance all possible runs together. Unknown event names and empty active
-- sets yield the empty residual; a single selected run would be unsound.
stepNFA :: NFA -> NFAState -> Event -> NFAState
stepNFA machine (NFAState states) symbol = close machine targets
  where
    targets = foldl' collect IntSet.empty (IntSet.toList states)
    collect found state = found `IntSet.union` Map.findWithDefault IntSet.empty symbol
        (IntMap.findWithDefault Map.empty state (letterEdges machine))
