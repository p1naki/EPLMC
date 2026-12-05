-- | Explicit-state model checker for Sujata Ghosh's EPL logic, evaluating
-- epistemic formulas with public observations and protocol updates.
-- Models use association lists for valuations and expectations, and lists
-- of equivalence classes for each agent's indistinguishability relation.
-- Lookups assume complete tables and valid partitions; constructors do not
-- check those invariants.
module EPLMC
    ( EpExpM(..), EPLForm(..), PrtM(..), PtdPrtM, ComM(..)
    , relE, impl, returnObX, isTrueAt, isTrueAtWith, publicObservationWitnesses, updPO, relP
    , prtProduct', buildPrdMap, returnState, xtractInt, convertCom, prtProduct
    , tupleListToErel, nubPart, tupleToList, tupleListToList
    ) where

import qualified Data.Map as Map
import Data.List (nub,sort)
import Data.Maybe (catMaybes)

import Util (apply,restrict,Erel,bl,fusion,Agent(..))

import ObExpr
import Ob2DFA
import qualified Observation as Obs
import ObNFA (nfaBackend)
import BoolForm
import PrtExpr
import EPLSyntax (EPLForm(..), PrtM(..), PtdPrtM)

-- | An epistemic expectation model. The fields, in order, are worlds,
-- agents, propositions true at each world, expected observation expressions,
-- and an equivalence relation for each agent. World identifiers should be
-- unique and every world must occur in the valuation and expectation tables.
data EpExpM state = Mo
    [state]
    [Agent]
    [(state,[Proposition])]
    [(state,ObExpr)]
    [(Agent,Erel state)]
    deriving (Eq)

instance Show state => Show (EpExpM state) where
  show (Mo worlds ags val expectations accs) = concat
    [ "Mo\n  "
    , show worlds, "\n  "
    , show ags, "\n  "
    , show val, "\n  "
    , show expectations, "\n  "
    , show accs, "\n  "
    ]

-- | Look up an agent's epistemic relation; fail if the agent has no entry.
relE :: Show a => Agent -> EpExpM a -> Erel a
relE ag (Mo _ _ _ _ rels) = apply rels ag

-- | Encode material implication as the disjunction of a negated premise
-- and its conclusion.
impl :: EPLForm a -> EPLForm a -> EPLForm a
impl form1 form2 = Disj [Ng form1, form2]

-- | Retrieve a world's expectation expression; fail if it is missing.
returnObX :: (Eq a, Ord a, Show a) => a -> EpExpM a -> ObExpr
returnObX s (Mo _ _ _ obs _) = apply obs s

-- | Evaluate at one world of an integer-indexed model. Empty conjunctions
-- are true and empty disjunctions are false. Knowledge checks every world
-- in the selected agent's equivalence class.
--
-- Expectations are compiled to NFAs once per installed model. Public
-- observations explore full-model residual configurations, including epsilon
-- and all feasible prefixes in the requested observation language. Every
-- resulting model must satisfy the body; no feasible observation means True.
-- Protocol installation replaces expectations, as in the journal semantics.
-- The Bool API still assumes complete model tables and valid partitions.
isTrueAt :: EpExpM Int -> Int -> EPLForm Int -> Bool
isTrueAt = isTrueAtWith nfaBackend

-- | Evaluate using an alternative observation-language backend satisfying
-- the laws in Observation. Formula semantics and epistemic relations do not
-- depend on NFA internals. This is still explicit model checking: adding a
-- symbolic representation of worlds/relations requires a further backend.
isTrueAtWith :: Ord residual => Obs.ObservationBackend machine residual
    -> EpExpM Int -> Int -> EPLForm Int -> Bool
isTrueAtWith backend model = evaluateCompiled backend (compileModel backend model)

-- | Internal model with shared language graphs and persistent residual states.
-- World identifiers and valuations do not change during public observation.
-- No regex is reconstructed from an automaton when evaluating nested formulas.
data CompiledModel machine residual = CompiledModel
    { compiledWorlds :: [Int]
    , compiledAgents :: [Agent]
    , compiledValuations :: [(Int, [Proposition])]
    , compiledExpectations :: Map.Map Int (Obs.Residual machine residual)
    , compiledRelations :: [(Agent, Erel Int)]
    }

-- | Compile input expectations once, preserving the public model's world order.
compileModel :: Obs.ObservationBackend machine residual -> EpExpM Int -> CompiledModel machine residual
compileModel backend (Mo worlds agents valuations expectations relations) =
    CompiledModel worlds agents valuations
        (Map.fromList [(world, Obs.compileResidual backend (apply expectations world)) | world <- worlds])
        relations

-- | Install one reachable residual map and restrict all epistemic tables to
-- its surviving worlds. ObservationOutcomes already removes empty residuals.
restrictCompiled :: CompiledModel machine residual
    -> Map.Map Int (Obs.Residual machine residual) -> CompiledModel machine residual
restrictCompiled model expectations = model
    { compiledWorlds = worlds
    , compiledValuations = [(world, apply (compiledValuations model) world) | world <- worlds]
    , compiledExpectations = expectations
    , compiledRelations = [(agent, restrict worlds relation) | (agent, relation) <- compiledRelations model]
    }
  where worlds = filter (`Map.member` expectations) (compiledWorlds model)

-- | Recursive semantic clauses. Observation exploration handles cycles by
-- finite configuration keys; recursive calls here descend through the formula.
evaluateCompiled :: Ord residual => Obs.ObservationBackend machine residual
    -> CompiledModel machine residual -> Int -> EPLForm Int -> Bool
evaluateCompiled _ _ _ Top = True
evaluateCompiled _ model world (Prp proposition) = proposition `elem` apply (compiledValuations model) world
evaluateCompiled backend model world (Ng formula) = not (evaluateCompiled backend model world formula)
evaluateCompiled backend model world (Conj formulas) = all (evaluateCompiled backend model world) formulas
evaluateCompiled backend model world (Disj formulas) = any (evaluateCompiled backend model world) formulas
evaluateCompiled backend model world (Kn agent formula) =
    all (\other -> evaluateCompiled backend model other formula)
        (bl (apply (compiledRelations model) agent) world)
evaluateCompiled backend model world (PO expression formula) =
    all (\expectations -> evaluateCompiled backend (restrictCompiled model expectations) world formula)
        (Obs.observationOutcomes backend (Obs.compileLanguage backend expression) world
            (compiledExpectations model))
evaluateCompiled backend model world (PU (protocol@(Po _ _ protocols _), event) formula)
    | obEmpty (ptConvert (apply protocols event) (apply (compiledValuations model) world)) = True
    | otherwise = evaluateCompiled backend (compileModel backend (convertCom productModel)) productWorld formula
  where
    productModel = protocolProduct (compiledWorlds model) (compiledAgents model)
        (compiledValuations model) (compiledRelations model) protocol
    productWorld = xtractInt (Map.lookup (world, event) (buildPrdMap productModel))

-- | Legacy two-DFA witness helper, retained for existing callers. It is NOT
-- used by isTrueAt: it cannot distinguish effects at other worlds and keeps
-- the old disjunctive product acceptance. Use Observation.observationOutcomes
-- for model checking. Select one witness for each old expectation partition.
-- No-path results are dropped. An empty witness is retained only if the observation
-- itself accepts epsilon: the product's disjunctive acceptance can otherwise
-- accept an empty path solely because a partition marks its start as final.
-- Inputs should have their '#' marker transitions removed. Structural DFA
-- failures propagate as Left instead of being mistaken for absent witnesses.
publicObservationWitnesses :: ObDFA -> ObDFA -> Either DfaError [ObservationWord]
publicObservationWitnesses observation@(ObD start _ _ finals _) expectation = do
    products <- mapM (convertProductChecked observation) (findPartitions expectation)
    witnesses <- mapM findWitness products
    Right [word | word <- catMaybes witnesses, not (null word) || start `elem` finals]

-- | Consume a sequence of named events at every world, retaining worlds whose
-- residual language is nonempty. Restrict valuations and accessibility to
-- those worlds and store their residual expectations. Each residual is
-- shared between the survival check and the stored expectation, preserving
-- the input world order. The observation expression is shared across worlds.
-- An empty observation returns the original model without simplifying its
-- expectations or filtering any worlds.
updPO :: (Show state, Ord state) => EpExpM state -> ObservationWord -> EpExpM state
updPO m [] = m
updPO (Mo states agents val obs rels) w =
    Mo states' agents val' obs' rels' where
    observation = makeObs w
    obs'    = [ (s, residual)
              | s <- states
              , let residual = obRedux (obQ (apply obs s) observation)
              , not (obEmpty residual)
              ]
    states' = map fst obs'
    val'    = [ (s, apply val s) | s <- states' ]
    rels'   = [ (ag, restrict states' r) | (ag,r) <- rels ]

-- | Look up an agent's event relation; fail if its entry is missing.
relP :: Show a => Agent -> PrtM a -> Erel a
relP ag (Po _ _ _ accs) = apply accs ag

-- | Intermediate product model. States are (world, event) pairs, followed
-- by agents, valuations, expectations, and accessibility as explicit pairs
-- of product states. convertCom turns this representation into EpExpM Int.
data ComM a = Com
    [(a,a)]
    [Agent]
    [((a,a),[Proposition])]
    [((a,a),ObExpr)]
    [(Agent,[((a,a),(a,a))])]
    deriving (Eq)

instance Show state => Show (ComM state) where
  show (Com worlds ags val obs accs) = concat
    [ "Com\n  "
    , show worlds, "\n  "
    , show ags, "\n  "
    , show val, "\n  "
    , show obs, "\n  "
    , show accs, "\n  "
    ]

-- | Keep world/event pairs whose valuation-resolved protocol language is nonempty.
-- Valuations come from the world; expectations are replaced by the resolved
-- protocol expression. The old expectations are not combined with it.
-- Each resolved expression is shared between the survival check and the
-- stored expectation. Pairs retain their input order: worlds first, then
-- events within each world.
-- Accessibility requires membership in the same class in both input
-- models. Every epistemic agent needs a relation in the protocol model;
-- the protocol model's own agent list is not used to enforce this.
prtProduct' :: (Eq a,Show a) => EpExpM a -> PrtM a -> ComM a
prtProduct' (Mo worlds ags val _ accs) = protocolProduct worlds ags val accs

-- | Shared protocol installation for public regex models and compiled models.
-- Only the epistemic skeleton is needed: installation replaces, rather than
-- combines with, the previous expectations. Event tests use each world's
-- valuation. Exact language emptiness decides which world/event pairs survive.
protocolProduct :: (Eq a, Show a) => [a] -> [Agent]
    -> [(a, [Proposition])] -> [(Agent, Erel a)] -> PrtM a -> ComM a
protocolProduct worlds ags val accs (Po objects _ prt paccs)
  = Com worlds' ags val' obs' accs' where
    obs'    = [ ((s,t), resolved)
              | s <- worlds
              , t <- objects
              , let resolved = obRedux (ptConvert (apply prt t) (apply val s))
              , not (obEmpty resolved)
              ]
    worlds' = map fst obs'
    val'    = [(p,apply val (fst p))  | p <- worlds']
    accs'   = [(ag, worldList ag) | ag <- ags]
    worldList ag = [(x,y) | x <- worlds', y <- worlds', sameClass ag x y]
    sameClass ag (world,event) (otherWorld,otherEvent) =
        bl (apply accs ag) world == bl (apply accs ag) otherWorld
        && bl (apply paccs ag) event == bl (apply paccs ag) otherEvent

-- | Number product states from 1 in their list order. States must be unique:
-- Map.fromList would retain only the last identifier for a duplicate pair.
buildPrdMap ::(Ord a) => ComM a -> Map.Map (a,a) Int
buildPrdMap (Com worlds _ _ _ _) =
    Map.fromList $ zip worlds [1.. length worlds]

-- | Rebuild the product's numbering and look up a surviving world/event
-- pair. A pair excluded by the protocol predicate causes an error.
returnState :: (Ord a, Show a) => EpExpM a -> PrtM a -> (a,a) -> Int
returnState m p tup = xtractInt $ Map.lookup tup sMap
    where sMap = buildPrdMap $ prtProduct' m p

-- | Extract a required identifier, raising an error for a failed lookup.
xtractInt :: Maybe Int -> Int
xtractInt t = case t of
  Just a -> a
  Nothing -> error "No valid value"

-- | Replace all product-state pairs with integer identifiers and merge
-- accessibility edges into equivalence classes. Every referenced pair must
-- occur in the state list. Edge endpoints are sorted and deduplicated before
-- fusion so the resulting classes contain distinct, ascending identifiers.
convertCom :: (Ord a) => ComM a -> EpExpM Int
convertCom c@(Com worlds ags val obs accs) = (Mo worlds' ags val' obs' accs') where
    sMap    = buildPrdMap c
    worlds' = [xtractInt $ Map.lookup f sMap | f <- worlds]
    val'    = [(xtractInt $ Map.lookup (fst f) sMap, snd f) | f <- val ]
    obs'    = [(xtractInt $ Map.lookup (fst f) sMap, snd f) | f <- obs ]
    accs'   = [(fst f, nubPart (tupleListToErel (snd f) sMap)) | f <- accs]

-- | Construct the protocol product and convert it to an integer model.
prtProduct :: (Eq a,Show a, Ord a) => EpExpM a -> PrtM a -> EpExpM Int
prtProduct m p = convertCom $ prtProduct' m p

-- | Translate accessibility edges into numbered pairs, then fuse overlaps.
-- Sort and deduplicate each edge's endpoints to meet fusion's preconditions.
-- For example, numbered edges (2,1) and (1,3) become [1,2] and [1,3], which
-- fuse into [1,2,3]. A self-loop contributes a singleton class.
-- Every endpoint must occur in sMap or the identifier lookup raises an error.
tupleListToErel :: (Ord a) => [((a,a),(a,a))] -> Map.Map (a,a) Int -> Erel Int
tupleListToErel lst sMap = fusion $ map (nub . sort) $ tupleListToList
                           [ (xtractInt $ Map.lookup (fst f) sMap,
                             xtractInt $ Map.lookup (snd f) sMap)
                             | f <- lst]

-- | Remove repeated identifiers within each class, preserving order.
-- This does not remove duplicate classes or repair overlapping classes.
nubPart :: Erel Int -> Erel Int
nubPart l = map (nub) l

-- | Represent an edge as a two-element list, without sorting its endpoints.
tupleToList :: (Int,Int) -> [Int]
tupleToList tup = [fst tup, snd tup]

-- | Convert edges to source/target lists without sorting or deduplication.
-- tupleListToErel normalizes these lists before passing them to fusion.
tupleListToList :: [(Int,Int)] -> [[Int]]
tupleListToList = map tupleToList
