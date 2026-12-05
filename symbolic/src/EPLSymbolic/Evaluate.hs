-- | Evaluate EPL formulas as BDD sets of worlds. Knowledge looks for related
-- worlds where the body is false. Observations use BDD reachability, and
-- protocol installation adds event bits without listing world-event pairs.
module EPLSymbolic.Evaluate (evaluateModel) where

import qualified Data.Map.Strict as Map
import BoolForm (BForm(..))
import EPLSyntax (EPLForm(..), PrtM(..))
import ObExpr (ObExpr(..), obRedux)
import PrtExpr (PrtExpr(..))
import EPLSymbolic.BDD
import EPLSymbolic.Model
import EPLSymbolic.Observation (observationFailures)

-- | Return exactly the current worlds satisfying a validated formula.
-- Complements are relative to the live domain, never to all bit assignments.
-- This internal function relies on compileModel/validateFormula invariants.
evaluateModel :: Model -> EPLForm Int -> Diagram
evaluateModel model _ | modelDomain model == false = false
evaluateModel model Top = modelDomain model
evaluateModel model (Prp proposition) = intersection (modelDomain model)
    (Map.findWithDefault false proposition (modelValuations model))
evaluateModel model (Ng formula) = difference (modelDomain model) (evaluateModel model formula)
evaluateModel model (Conj formulas) = conjunction
    (modelDomain model : map (evaluateModel model) formulas)
evaluateModel model (Disj formulas) = disjunction (map (evaluateModel model) formulas)
evaluateModel model (Kn agent formula) = difference domain counterexamples
  where
    domain = modelDomain model
    variables = modelVariables model
    failures = prime variables (difference domain (evaluateModel model formula))
    counterexamples = exists (map (+ 1) variables)
        (intersection (modelRelations model Map.! agent) failures)
evaluateModel model (PO expression formula) = difference (modelDomain model) failures
  where
    -- Keep an original world unless some accepted observation makes the body
    -- false there. Worlds where that observation is impossible contribute no
    -- failure. Variables from outer observations are left in the result.
    failures = observationFailures model expression (\updated -> evaluateModel updated formula)
evaluateModel model (PU (protocol, event) formula) = difference (modelDomain model) failures
  where
    (updated, eventVariables, eventRegions) = installProtocol model protocol
    -- Project only the designated event's failures back to the original world
    -- bits. A disabled event has no product world, hence the modality is true.
    failures = exists eventVariables (intersection (eventRegions Map.! event)
        (difference (modelDomain updated) (evaluateModel updated formula)))

-- | Add event bits to describe the product model. Two product worlds are
-- related when both their old worlds and their events are related. Facts keep
-- their old values; the resolved protocol expressions replace expectations.
installProtocol :: Model -> PrtM Int -> (Model, [Int], Map.Map Int Diagram)
installProtocol model (Po events _ expressions relations) = (updated, eventVariables, eventRegions)
  where
    fresh = modelNextVariable model
    eventVariables = map (+ fresh) (currentVariables (bitWidth (length events)))
    nextVariable = fresh + 2 * length eventVariables
    eventRegions = Map.fromList [(event, cube eventVariables code) | (event, code) <- zip events [0..]]
    region event = eventRegions Map.! event
    grouped = Map.fromListWith (\left right -> disjunction [left, right])
        [ (obRedux expression, intersection guard (region event))
        | (event, protocol) <- expressions
        , (expression, guard) <- Map.toAscList (resolveExpression model protocol) ]
    expectations = compileGroups grouped
    domain = disjunction (map groupWorlds expectations)
    eventRelations = Map.fromList
        [(agent, partitionRelation eventVariables region classes) | (agent, classes) <- relations]
    updated = Model (modelVariables model ++ eventVariables) nextVariable domain (modelValuations model)
        (Map.intersectionWith intersection (modelRelations model) eventRelations) expectations

-- | Split worlds by Boolean tests and group equal resulting expressions.
-- Each group has a BDD condition; individual worlds are not listed.
-- Empty-language branches must remain until their enclosing operators have
-- been resolved: for example, the star of a failed test accepts epsilon.
resolveExpression :: Model -> PrtExpr -> Map.Map ObExpr Diagram
resolveExpression model = resolve
  where
    domain = modelDomain model
    singleton expression = Map.singleton expression domain
    merge = Map.fromListWith (\left right -> disjunction [left, right])
        . filter ((/= false) . snd)
    resolve PtDel = singleton ObDel
    resolve PtEps = singleton ObEps
    resolve (PtLit symbol) = singleton (ObLit symbol)
    resolve (PtTest formula) = merge [(ObEps, yes), (ObDel, difference domain yes)]
      where yes = booleanTest model formula
    resolve (PtAlt left right) = combine ObAlt (resolve left) (resolve right)
    resolve (PtCat left right) = combine ObCat (resolve left) (resolve right)
    resolve (PtStar expression) = merge
        [(obRedux (ObStar residual), guard) | (residual, guard) <- Map.toAscList (resolve expression)]
    combine constructor left right = merge
        [(obRedux (constructor l r), intersection gl gr)
        | (l, gl) <- Map.toAscList left, (r, gr) <- Map.toAscList right]

-- | Interpret protocol tests over the original valuation at each world.
-- Tests consume no event and do not change facts.
booleanTest :: Model -> BForm -> Diagram
booleanTest model (PrpB proposition) = evaluateModel model (Prp proposition)
booleanTest model (BNeg formula) = difference (modelDomain model) (booleanTest model formula)
booleanTest model (BAnd left right) = intersection (booleanTest model left) (booleanTest model right)
booleanTest model (BOr left right) = disjunction [booleanTest model left, booleanTest model right]
