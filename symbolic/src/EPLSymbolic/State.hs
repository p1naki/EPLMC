-- | Build a model from Boolean conditions without listing its worlds.
-- State variables may distinguish worlds even when their EPL facts agree.
module EPLSymbolic.State
    ( StateModelSpec(..), StateModel(..), StateSet(..), compileStateModel
    , satisfyStates, isTrueAtState, memberState
    ) where

import Control.Monad (foldM, unless, when)
import Data.Bifunctor (first)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import BoolForm (Proposition(..))
import EPLNames (isPropositionName)
import EPLSyntax (EPLForm(..))
import ObExpr (ObExpr, obEmpty)
import Util (Agent)
import EPLSymbolic.BDD
import EPLSymbolic.Model (Model(..), SymbolicError(..), compileGroups, validateFormula)
import EPLSymbolic.Evaluate (evaluateModel)

-- | Conditions use the Boolean part of EPL: Top, named Prp, Ng, Conj, and Disj.
-- In conditions, names refer to state variables, not to EPL propositions.
-- Agents observe variables; expectation conditions must partition valid worlds.
data StateModelSpec = StateModelSpec
    { stateVariables :: [String]
    , stateConstraint :: EPLForm Int
    , statePropositions :: [(Proposition, EPLForm Int)]
    , stateAgents :: [(Agent, [String])]
    , stateExpectations :: [(EPLForm Int, ObExpr)]
    }

-- | A validated model together with the variable names used to query it.
data StateModel = StateModel [(String, Int)] Model

-- | Satisfying assignments, retaining their model's names and valid-world set.
data StateSet = StateSet StateModel Diagram

-- | Construct BDDs directly from conditions. Reject unknown variables, an empty
-- domain, overlapping or missing expectations, and empty expectation languages.
compileStateModel :: StateModelSpec -> Either SymbolicError StateModel
compileStateModel spec = first InvalidModel $ do
    unique "variables" names
    mapM_ (\name -> unless (isPropositionName name)
        (Left ("variables: invalid name " ++ show name))) names
    unique "propositions" (map fst (statePropositions spec))
    unique "agents.id" (map fst (stateAgents spec))
    domain <- condition "constraint" (stateConstraint spec)
    when (domain == false) (Left "constraint: no valid worlds")
    valuations <- mapM (compileProposition domain) (statePropositions spec)
    relations <- mapM (compileAgent domain) (zip [0 :: Int ..] (stateAgents spec))
    expectations <- mapM (compileExpectation domain)
        (zip [0 :: Int ..] (stateExpectations spec))
    covered <- foldM addRegion false (zip [0 :: Int ..] expectations)
    unless (covered == domain) (Left "expectations: conditions do not cover every valid world")
    let groups = Map.fromListWith (\a b -> disjunction [a, b]) expectations
        model = Model variables (2 * length variables) domain
            (Map.fromList valuations) (Map.fromList relations) (compileGroups groups)
    pure (StateModel encoding model)
  where
    names = stateVariables spec
    variables = currentVariables (length names)
    encoding = zip names variables
    table = Map.fromList encoding
    condition = compileCondition table
    compileProposition domain (proposition, expression) = do
        let field = "propositions[" ++ show proposition ++ "]"
        case proposition of
            NamedProp name -> unless (isPropositionName name) (Left (field ++ ": invalid name"))
            P _ -> Right ()
        value <- condition field expression
        pure (proposition, intersection domain value)
    compileAgent domain (index, (agent, observed)) = do
        let field = "agents[" ++ show index ++ "].observes"
        unique field observed
        bits <- mapM (lookupVariable field table) observed
        let agree v = disjunction
                [ conjunction [variable v, variable (v + 1)]
                , difference true (disjunction [variable v, variable (v + 1)]) ]
        pure (agent, conjunction (domain : prime variables domain : map agree bits))
    compileExpectation domain (index, (guard, expression)) = do
        let field = "expectations[" ++ show index ++ "]"
        region <- condition (field ++ ".when") guard
        when (obEmpty expression) (Left (field ++ ".expectation: language is empty"))
        pure (expression, intersection domain region)
    addRegion covered (index, (_, region)) = do
        when (intersection covered region /= false)
            (Left ("expectations[" ++ show index ++ "].when: overlaps an earlier condition"))
        pure (disjunction [covered, region])

-- | Boolean conditions refer only to declared state variables. Checking every
-- branch rejects unknown names even when another branch is already true.
compileCondition :: Map.Map String Int -> String -> EPLForm Int -> Either String Diagram
compileCondition variables field = go
  where
    go Top = Right true
    go (Prp (NamedProp name)) = variable <$> lookupVariable field variables name
    go (Ng formula) = difference true <$> go formula
    go (Conj formulas) = conjunction <$> mapM go formulas
    go (Disj formulas) = disjunction <$> mapM go formulas
    go _ = Left (field ++ ": expected a Boolean condition over named state variables")

lookupVariable :: String -> Map.Map String Int -> String -> Either String Int
lookupVariable field variables name = case Map.lookup name variables of
    Nothing -> Left (field ++ ": unknown variable " ++ show name)
    Just index -> Right index

unique :: Ord a => String -> [a] -> Either String ()
unique field values = unless (Set.size (Set.fromList values) == length values)
    (Left (field ++ ": duplicate entry"))

-- | Compute satisfying assignments without enumerating them. Formula references
-- are checked in every branch before the existing evaluator is called.
satisfyStates :: StateModel -> EPLForm Int -> Either SymbolicError StateSet
satisfyStates compiled@(StateModel _ model) formula = do
    validateFormula (Map.keys (modelRelations model)) formula
    pure (StateSet compiled (evaluateModel model formula))

-- | Check one complete assignment. Missing, extra, or repeated variables and
-- assignments outside the model's constraint are errors, not false results.
isTrueAtState :: StateModel -> [(String, Bool)] -> EPLForm Int -> Either SymbolicError Bool
isTrueAtState compiled assignment formula = do
    point <- assignmentCube compiled assignment
    StateSet _ result <- satisfyStates compiled formula
    pure (intersection point result /= false)

-- | Query a satisfaction set using the variable names of its original model.
memberState :: [(String, Bool)] -> StateSet -> Either SymbolicError Bool
memberState assignment (StateSet compiled result) = do
    point <- assignmentCube compiled assignment
    pure (intersection point result /= false)

-- | Encode only the requested assignment; the model's other worlds stay implicit.
assignmentCube :: StateModel -> [(String, Bool)] -> Either SymbolicError Diagram
assignmentCube (StateModel encoding model) assignment = first InvalidModel $ do
    unique "actual_state" (map fst assignment)
    let values = Map.fromList assignment
    unless (Map.keysSet values == Set.fromList (map fst encoding))
        (Left "actual_state: assign every declared variable exactly once, with no extra variables")
    let point = conjunction
            [ if values Map.! name then variable index else difference true (variable index)
            | (name, index) <- encoding ]
    when (intersection point (modelDomain model) == false)
        (Left "actual_state: assignment does not satisfy constraint")
    pure point
