-- | Representation-independent operations on observation languages and an
-- explicit reference implementation of the journal paper's finite partition
-- construction. A partition records residual expectations at EVERY world.
-- See van Ditmarsch, Ghosh, Verbrugge and Wang, Hidden Protocols (2014),
-- Definition 8 and the model-checking discussion following Proposition 14.
--
-- The backend describes languages over finitely many named events. It does not prescribe
-- NFA sets, DFA identifiers, or regular-expression syntax as residual states.
-- Symbolic epistemic models or predicate-labelled alphabets would additionally
-- need a different exploration layer; this module remains an explicit oracle.
module Observation
    ( ObservationBackend(..), Residual, compileResidual, consume
    , observationOutcomes
    ) where

import Data.List (foldl')
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import ObExpr (ObExpr, Event, ObservationWord)

-- | An immutable compiled language and its current residual state.
-- States must only be used with the machine that produced them.
type Residual machine state = (machine, state)

-- | Operations required by the evaluator. Backend laws:
--
-- * 'advance' consumes one complete event name, computing a language residual.
-- * 'acceptsEmpty' tests epsilon membership; 'isEmpty' tests emptiness of the
--   WHOLE remaining language. A nonaccepting state need not be empty.
-- * 'alphabet' is finite and contains every event occurring in an accepted
--   word. Advancing on any other event produces an empty residual.
-- * For each fixed machine, reachable states have finitely many 'Ord' keys.
--   Equal keys must denote equal residual languages. The converse is optional:
--   minimization is not required. Empty residuals remain empty after a step.
--
-- These laws, rather than a particular automaton representation, justify
-- termination and merging in 'observationOutcomes'.
data ObservationBackend machine state = ObservationBackend
    { compileLanguage :: ObExpr -> machine
    , initialState :: machine -> state
    , advance :: machine -> state -> Event -> state
    , acceptsEmpty :: machine -> state -> Bool
    , isEmpty :: machine -> state -> Bool
    , alphabet :: machine -> [Event]
    }

-- | Compile once and retain the machine while its residual state changes.
compileResidual :: ObservationBackend machine state -> ObExpr -> Residual machine state
compileResidual backend expression = (machine, initialState backend machine)
  where machine = compileLanguage backend expression

-- | Consume a concrete word, including the identity update for the empty word.
consume :: ObservationBackend machine state -> Residual machine state -> ObservationWord -> Residual machine state
consume backend (machine, state) word =
    (machine, foldl' (advance backend machine) state word)

-- | Enumerate representatives of distinct reachable updated expectation maps.
-- The actual world must be present in the input map. A word contributes an
-- outcome only when it belongs to the observation language AND the actual
-- world's residual expectation is nonempty (the word may be just a prefix).
-- Worlds with empty residuals are removed from each yielded map.
--
-- Exploration keys pair the observation state with the residual states of
-- ALL input worlds, including dead ones. This preserves correlations caused
-- by the same observation and distinguishes future behaviour under nested
-- modalities. Merely grouping words by the actual world's accepting state
-- is insufficient. Different observation states with the same full residual
-- map yield only one outcome. No witness strings or full DFA are constructed.
--
-- The lazy depth-first traversal allows a universal caller to stop at its
-- first counterexample. It stores visited configurations and may still use
-- exponential space; it is not a polynomial-space or symbolic algorithm.
observationOutcomes :: (Ord world, Ord state)
    => ObservationBackend machine state
    -> machine
    -> world
    -> Map.Map world (Residual machine state)
    -> [Map.Map world (Residual machine state)]
observationOutcomes backend observation actual expectations =
    case Map.lookup actual machines of
        Nothing -> error "observationOutcomes: actual world is missing"
        Just actualMachine -> explore actualMachine Set.empty Set.empty [start]
  where
    machines = Map.map fst expectations
    start = (initialState backend observation, Map.map snd expectations)
    symbols = Set.toAscList (Set.fromList (alphabet backend observation))
    empty = isEmpty backend
    materialize states = Map.filter (not . uncurry empty)
        (Map.intersectionWith (,) machines states)
    nextStates states symbol = Map.intersectionWith
        (\machine state -> advance backend machine state symbol) machines states
    actualEmpty machine states = case Map.lookup actual states of
        Nothing -> error "observationOutcomes: incomplete residual configuration"
        Just state -> empty machine state
    explore _ _ _ [] = []
    explore actualMachine visited emitted (configuration@(obState, states) : pending)
        | configuration `Set.member` visited = continue
        | empty observation obState || actualEmpty actualMachine states = continue
        | acceptsEmpty backend observation obState && states `Set.notMember` emitted =
            materialize states : explore actualMachine visited' (Set.insert states emitted) next
        | otherwise = explore actualMachine visited' emitted next
      where
        continue = explore actualMachine visited emitted pending
        visited' = Set.insert configuration visited
        next = [ (advance backend observation obState symbol, nextStates states symbol)
               | symbol <- symbols ] ++ pending
