-- | Validated conversion from explicit models to BDDs. World identifiers are
-- encoded independently of proposition valuations, preserving worlds that
-- agree on facts but differ in expectations or epistemic relations.
module EPLSymbolic.Model
    ( SymbolicModel(..), Model(..), ExpectationGroup(..), SymbolicError(..)
    , compileModel, compileGroups, initialResidual, partitionRelation, validateFormula
    ) where

import Control.Monad (unless, when)
import Data.List (sort)
import qualified Data.IntMap.Strict as IntMap
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import BoolForm (Proposition)
import EPLMC (EpExpM(..))
import EPLSyntax (EPLForm(..), PrtM(..))
import ObExpr (ObExpr, obEmpty)
import ObNFA (NFA, nfaBackend, nfaStateMembers)
import qualified Observation as Obs
import Util (Agent)
import EPLSymbolic.BDD

-- | Input errors are reported before evaluation, including formulas in
-- branches that would otherwise be vacuous. The original core's partial
-- constructors and evaluation API are unchanged.
data SymbolicError
    = InvalidModel String
    | InvalidProtocol String
    | UnknownAgent Agent
    | UnknownWorld Int
    | UnknownProtocolEvent Int
    deriving (Eq, Show)

-- | Public models retain original identifiers only for input/output. Recursive
-- evaluation uses 'Model', including after symbolic protocol installation.
data SymbolicModel = SymbolicModel
    { originalWorlds :: [(Int, Int)] -- ^ Original identifier and dense BDD code, in input order.
    , symbolicModel :: Model
    }

-- | A model whose fields may depend on earlier observations. The world
-- variables identify worlds; the other variables describe the observation
-- state shared by all worlds. Knowledge may change only the world variables.
-- The domain records which worlds still exist for each observation state.
data Model = Model
    { modelVariables :: [Int]  -- ^ Current world and installed event bits.
    , modelNextVariable :: Int -- ^ First unused even variable number.
    , modelDomain :: Diagram
    , modelValuations :: Map.Map Proposition Diagram
    , modelRelations :: Map.Map Agent Diagram
    , modelExpectations :: [ExpectationGroup]
    }

-- | Worlds sharing an expectation automaton. Each entry in groupResidual says
-- when that NFA state is active. These conditions can depend on observations,
-- so a group may have different remaining expectations after different words.
-- Missing entries mean False. The model domain excludes worlds in dead groups.
data ExpectationGroup = ExpectationGroup
    { groupWorlds :: Diagram
    , groupMachine :: NFA
    , groupResidual :: IntMap.IntMap Diagram
    }

-- | Validate a finite, nonempty explicit expectation model and encode it.
-- World/agent identifiers must be unique, tables complete, agent partitions
-- disjoint and complete, and each expectation language nonempty. Repeated
-- propositions in a valuation are harmless. No agent is also a valid choice.
compileModel :: EpExpM Int -> Either SymbolicError SymbolicModel
compileModel (Mo worlds agents valuations expectations relations) = do
    either (Left . InvalidModel) Right $ do
        when (null worlds) (Left "worlds: expected at least one world")
        unique "worlds" worlds
        unique "agents" agents
        completeTable "valuations" worlds valuations
        completeTable "expectations" worlds expectations
        partitions "relations" worlds agents relations
        mapM_ (\(world, expression) -> when (obEmpty expression)
            (Left ("expectations[" ++ show world ++ "]: empty language"))) expectations
    Right (SymbolicModel codes model)
  where
    codes = zip worlds [0..]
    width = bitWidth (length worlds)
    variables = currentVariables width
    worldRegions = Map.fromList [(world, cube variables code) | (world, code) <- codes]
    region world = worldRegions Map.! world -- Validated complete before this is evaluated.
    model = Model variables (2 * width) (disjunction (Map.elems worldRegions))
        (Map.fromListWith (\left right -> disjunction [left, right])
            [(proposition, region world) | (world, facts) <- valuations, proposition <- facts])
        (Map.fromList [(agent, partitionRelation variables region classes)
            | (agent, classes) <- relations])
        (compileGroups (Map.fromListWith (\left right -> disjunction [left, right])
            [(expression, region world) | (world, expression) <- expectations]))

-- | Share an NFA across all worlds/events assigned the same expression.
-- Empty languages and empty BDD regions contribute no surviving worlds.
compileGroups :: Map.Map ObExpr Diagram -> [ExpectationGroup]
compileGroups regions =
    [ ExpectationGroup region machine (initialResidual machine)
    | (expression, region) <- Map.toAscList regions
    , region /= false, not (obEmpty expression)
    , let machine = Obs.compileLanguage nfaBackend expression ]

-- | Describe the initial active NFA states using constant Boolean values.
-- No observation has been consumed, so these values do not depend on history.
initialResidual :: NFA -> IntMap.IntMap Diagram
initialResidual machine = IntMap.fromList
    [(state, true) | state <- nfaStateMembers (Obs.initialState nfaBackend machine)]

-- | Encode equivalence classes as unions of class(x) AND class(y), avoiding
-- the explicit Cartesian list of related pairs. The partition is validated
-- by the caller. Variables may be world bits or a freshly appended event block.
partitionRelation :: [Int] -> (Int -> Diagram) -> [[Int]] -> Diagram
partitionRelation variables region classes = disjunction
    [ intersection block (prime variables block)
    | members <- classes, let block = disjunction (map region members) ]

-- | Check all agents and embedded protocol models before recursive evaluation.
-- Protocol installation preserves the agent set, so this check is independent
-- of which worlds survive observations or earlier installations.
validateFormula :: [Agent] -> EPLForm Int -> Either SymbolicError ()
validateFormula agents = visit
  where
    visit Top = Right ()
    visit (Prp _) = Right ()
    visit (Ng formula) = visit formula
    visit (Conj formulas) = mapM_ visit formulas
    visit (Disj formulas) = mapM_ visit formulas
    visit (Kn agent formula) = do
        unless (agent `elem` agents) (Left (UnknownAgent agent))
        visit formula
    visit (PO _ formula) = visit formula
    visit (PU (Po events protocolAgents expressions relations, event) formula) = do
        either (Left . InvalidProtocol) Right $ do
            when (null events) (Left "events: expected at least one event")
            unique "events" events
            unique "agents" protocolAgents
            unless (sort agents == sort protocolAgents) (Left "agents: must match the model")
            completeTable "protocols" events expressions
            partitions "relations" events protocolAgents relations
        unless (event `elem` events) (Left (UnknownProtocolEvent event))
        visit formula

unique :: Ord a => String -> [a] -> Either String ()
unique field values = unless (Set.size (Set.fromList values) == length values)
    (Left (field ++ ": duplicate identifier"))

completeTable :: Ord a => String -> [a] -> [(a, b)] -> Either String ()
completeTable field keys table = unless (sort keys == sort (map fst table))
    (Left (field ++ ": each identifier must occur exactly once"))

partitions :: String -> [Int] -> [Agent] -> [(Agent, [[Int]])] -> Either String ()
partitions field domain agents relations = do
    completeTable field agents relations
    mapM_ check relations
  where
    check (agent, classes) = do
        when (any null classes) (Left (field ++ "[" ++ show agent ++ "]: empty class"))
        unless (sort (concat classes) == sort domain)
            (Left (field ++ "[" ++ show agent ++ "]: classes must partition the domain"))
