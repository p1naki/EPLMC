-- | Symbolic model checking for EPL using BDD world sets/relations and
-- shared NFAs for expectations. Import qualified alongside EPLMC. Compile an
-- explicit model or a description in terms of Boolean state variables.
--
-- BDD reachability handles observation states without enumerating them. Initial
-- explicit conversion and requested result decoding read the original world list.
-- Protocol updates do not construct lists of world-event pairs.
module EPLSymbolic
    ( SymbolicModel, WorldSet, SymbolicError(..)
    , compileModel, satisfy, isTrueAt, satisfyingWorlds
    , memberWorld, worldSetMembers, worldSetNodeCount
    , StateModelSpec(..), StateModel, StateSet, compileStateModel
    , satisfyStates, isTrueAtState, memberState
    ) where

import qualified Data.Map.Strict as Map
import EPLSyntax (EPLForm)
import EPLSymbolic.BDD (Diagram, evaluateCode, nodeCount)
import EPLSymbolic.Model
import EPLSymbolic.Evaluate (evaluateModel)
import EPLSymbolic.State

-- | A symbolic satisfaction set paired with its original identifier encoding.
-- Keeping them together prevents querying a BDD with another model's codes.
-- The constructor is hidden; results always exclude unused bit assignments.
data WorldSet = WorldSet [(Int, Int)] Diagram

-- | Compute all satisfying worlds as a BDD. Every formula constructor,
-- including nested observations and protocol installations, is supported.
-- Malformed references anywhere in the formula are reported before evaluation.
satisfy :: SymbolicModel -> EPLForm Int -> Either SymbolicError WorldSet
satisfy compiled formula = do
    let model = symbolicModel compiled
    validateFormula (Map.keys (modelRelations model)) formula
    Right (WorldSet (originalWorlds compiled) (evaluateModel model formula))

-- | Check an original world identifier; compile once to check many formulas.
-- An absent identifier is an error, not a false result or an unused bit code.
isTrueAt :: SymbolicModel -> Int -> EPLForm Int -> Either SymbolicError Bool
isTrueAt compiled world formula = do
    case lookup world (originalWorlds compiled) of
        Nothing -> Left (UnknownWorld world)
        Just _ -> Right ()
    result <- satisfy compiled formula
    memberWorld world result

-- | Decode a symbolic result in original model order. Use 'satisfy' when
-- a BDD result is preferable to enumerating the satisfying identifiers.
satisfyingWorlds :: SymbolicModel -> EPLForm Int -> Either SymbolicError [Int]
satisfyingWorlds compiled formula = worldSetMembers <$> satisfy compiled formula

-- | Query a result using an identifier from its input model.
memberWorld :: Int -> WorldSet -> Either SymbolicError Bool
memberWorld world (WorldSet codes result) = case lookup world codes of
    Nothing -> Left (UnknownWorld world)
    Just code -> Right (evaluateCode code result)

-- | Enumerate satisfying original identifiers in the input model's order.
worldSetMembers :: WorldSet -> [Int]
worldSetMembers (WorldSet codes result) = [world | (world, code) <- codes, evaluateCode code result]

-- | Number of nodes reachable in the result BDD, including terminal nodes.
-- This measures the result diagram, not the whole model or peak memory use.
worldSetNodeCount :: WorldSet -> Int
worldSetNodeCount (WorldSet _ result) = nodeCount result
