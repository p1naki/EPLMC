-- | Find observation counterexamples with BDD reachability. Each NFA state
-- gets one Boolean variable saying whether it is active. Sets of these
-- combinations are kept as BDDs rather than lists.
module EPLSymbolic.Observation (observationFailures) where

import qualified Data.IntMap.Strict as IntMap
import Data.List (mapAccumL)
import ObExpr (Event, ObExpr)
import ObNFA (NFA, nfaBackend, nfaStates, nfaFinalState, nfaTransitions)
import qualified Observation as Obs
import EPLSymbolic.BDD
import EPLSymbolic.Model

-- | Boolean variables for an NFA and their starting values. Starting values
-- can be constants or conditions describing an outer observation.
data AutomatonBits = AutomatonBits
    { bitMachine :: NFA
    , stateVariables :: IntMap.IntMap Int
    , startingValues :: [(Int, Diagram)]
    }

-- | Return the input worlds where some accepted observation makes the body
-- false. The callback checks the body on a model whose remaining expectations
-- depend on fresh Boolean variables.
--
-- Starting with failures at accepted words, work backwards through event
-- steps until no more states are added. Then substitute the actual starting
-- values for the fresh variables. Earlier observation variables stay fixed;
-- every starting situation therefore gets its own answer, including when
-- this function is called inside another observation or knowledge operator.
observationFailures :: Model -> ObExpr -> (Model -> Diagram) -> Diagram
observationFailures model expression checkBody = substitute initial badStarts
  where
    observation = Obs.compileLanguage nfaBackend expression
    (observationBits, afterObservation) = allocate (modelNextVariable model)
        observation (initialResidual observation)
    (nextVariable, expectationBits) = mapAccumL allocateGroup afterObservation (modelExpectations model)
    allocateGroup fresh group =
        let (bits, next) = allocate fresh (groupMachine group) (groupResidual group)
        in (next, bits)
    machines = observationBits : expectationBits
    initial = concatMap startingValues machines
    groups = zipWith (\group bits -> group { groupResidual = activeStates bits })
        (modelExpectations model) expectationBits
    surviving = intersection (modelDomain model) (disjunction
        [intersection (groupWorlds group) (live bits)
        | (group, bits) <- zip groups expectationBits])
    steps = [concatMap (stepValues symbol) machines
        | symbol <- Obs.alphabet nfaBackend observation]
    accepted = variable (stateVariables observationBits IntMap.! nfaFinalState observation)
    updated = model
        { modelNextVariable = nextVariable
        , modelDomain = intersection surviving accepted
        , modelExpectations = groups
        }
    failures = difference (modelDomain updated) (checkBody updated)
    badStarts = predecessors steps failures

-- | Allocate a variable for every NFA state that can reach acceptance. Keep
-- its starting value separately to substitute after the backward search.
-- All active runs are represented by these bits; no DFA subsets are listed.
allocate :: Int -> NFA -> IntMap.IntMap Diagram -> (AutomatonBits, Int)
allocate fresh machine initial = (AutomatonBits machine variables starting, next)
  where
    states = nfaStates machine
    variables = IntMap.fromList (zip states [fresh, fresh + 2 ..])
    next = fresh + 2 * length states
    starting =
        [(bit, IntMap.findWithDefault false state initial)
        | (state, bit) <- IntMap.toAscList variables]

activeStates :: AutomatonBits -> IntMap.IntMap Diagram
activeStates = IntMap.map variable . stateVariables

-- | At least one active state can still reach acceptance. Nonaccepting
-- prefixes are live too; testing only the final state would discard them.
live :: AutomatonBits -> Diagram
live = disjunction . IntMap.elems . activeStates

-- | Compute the next value of every active-state bit for one event. A target is
-- active iff some active source has a move to it. Thus nondeterministic runs
-- are kept together rather than choosing one run as the observed outcome.
stepValues :: Event -> AutomatonBits -> [(Int, Diagram)]
stepValues symbol bits =
    [(bit, disjunction
        [variable (variables IntMap.! source)
        | source <- IntMap.findWithDefault [] target sources])
    | (target, bit) <- IntMap.toAscList variables]
  where
    variables = stateVariables bits
    sources = IntMap.fromListWith (++)
        [(target, [source]) | (source, target) <- nfaTransitions (bitMachine bits) symbol]

-- | Add all states that can reach a failure in one more step. Substituting a
-- step's next-state values into a failure condition gives its predecessors.
-- Each step uses the same event for every automaton. Unlisted variables, such
-- as the checked world and earlier observations, keep their values.
--
-- The initial set covers zero steps, so epsilon is included. Repeating until
-- the BDD stops changing handles arbitrarily long words and cycles exactly.
-- Unreachable bit combinations may occur in this set; substituting the valid
-- starting values in observationFailures excludes them from the answer.
predecessors :: [[(Int, Diagram)]] -> Diagram -> Diagram
predecessors steps failures = visit failures failures
  where
    visit seen frontier
        | frontier == false = seen
        | otherwise =
            let new = difference (disjunction [substitute step frontier | step <- steps]) seen
                seen' = disjunction [seen, new]
            in seen' `seq` visit seen' new
