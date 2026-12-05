{-# LANGUAGE OverloadedStrings #-}
-- | Load explicit or symbolic JSON models using the existing EPL parsers.
-- Validate input before retaining a model; no automata are stored in JSON.
module ModelInput
    ( LoadedModel, loadModel, decodeModel, checkLoadedFormulas, checkFormula
    ) where

import Control.Exception (ErrorCall, evaluate, try)
import Control.Monad (unless, when)
import Data.Aeson
    ( FromJSON(..), Object, Value(..), eitherDecodeStrict', withObject, (.:), (.:?), (.!=) )
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Aeson.Types (Parser)
import Data.Bifunctor (first)
import qualified Data.ByteString as BS
import Data.List (nub, sort)
import qualified Data.Map.Strict as Map
import System.IO.Error (tryIOError)

import BoolForm (Proposition(..))
import EPLFormParser (parseEPL)
import EPLInput (ParsedFormula(..), ProtocolEnv, resolveEPL)
import EPLMC (EpExpM(..), EPLForm(..), PrtM(..), isTrueAt)
import qualified EPLSymbolic as Symbolic
import ObExpr (ObExpr, obEmpty)
import ObParser (parseObExpr)
import PrtParser (parsePrtExpr)
import Util (Agent(..))

-- | File results and a query function retaining the validated model and selected
-- world. The function uses the evaluator chosen by the input version.
data LoadedModel = LoadedModel [Agent] ProtocolEnv [(String, Bool)]
    (EPLForm Int -> Either String Bool)

data InputSpec = ExplicitInput ModelSpec | SymbolicInput SymbolicSpec

-- | JSON input before validation. Expression strings are parsed separately
-- so errors can name the world or event field that supplied them.
data ModelSpec = ModelSpec
    { specActualWorld :: Int
    , specWorlds :: [WorldSpec]
    , specAgents :: [AgentSpec]
    , specFormulas :: [(String, String)] -- ^ JSON field path and formula text.
    , specProtocols :: Map.Map String ProtocolSpec
    }

-- | Version 2 describes worlds by Boolean conditions over named variables.
-- Conditions and expectations are still strings until their fields are parsed.
data SymbolicSpec = SymbolicSpec
    { symbolicVariables :: [String]
    , symbolicConstraint :: String
    , symbolicActualState :: Map.Map String Bool
    , symbolicPropositions :: Map.Map String String
    , symbolicAgents :: [ObservingAgentSpec]
    , symbolicExpectations :: [ExpectationSpec]
    , symbolicFormulas :: [(String, String)]
    , symbolicProtocols :: Map.Map String ProtocolSpec
    }

data ObservingAgentSpec = ObservingAgentSpec Int [String]
data ExpectationSpec = ExpectationSpec String String

-- | One world, its true propositions, and its expected observation language.
data WorldSpec = WorldSpec
    { worldId :: Int
    , worldPropositions :: [Proposition]
    , worldExpectation :: String
    }

-- | An agent and a partition of the enclosing model's worlds or events.
data AgentSpec = AgentSpec
    { agentId :: Int
    , agentClasses :: [[Int]]
    }

-- | A named protocol model, using the same agents as the epistemic model.
data ProtocolSpec = ProtocolSpec
    { protocolEvents :: [EventSpec]
    , protocolAgents :: [AgentSpec]
    }

-- | One protocol event and its expression, which may contain Boolean tests.
data EventSpec = EventSpec
    { eventId :: Int
    , eventProtocol :: String
    }

instance FromJSON InputSpec where
    parseJSON = withObject "model" $ \o -> do
        version <- o .: "version" :: Parser Int
        case version of
            1 -> ExplicitInput <$> parseJSON (Object o)
            2 -> SymbolicInput <$> parseJSON (Object o)
            _ -> fail "version: supported versions are 1 and 2"

instance FromJSON ModelSpec where
    parseJSON = withObject "model" $ \o -> do
        formulas <- parseFormulas o
        ModelSpec
            <$> o .: "actual_world"
            <*> o .: "worlds"
            <*> o .: "agents"
            <*> pure formulas
            <*> (o .:? "protocols" .!= Map.empty)

instance FromJSON SymbolicSpec where
    parseJSON = withObject "symbolic model" $ \o -> SymbolicSpec
        <$> o .: "variables"
        <*> o .: "constraint"
        <*> o .: "actual_state"
        <*> o .: "propositions"
        <*> o .: "agents"
        <*> o .: "expectations"
        <*> parseFormulas o
        <*> (o .:? "protocols" .!= Map.empty)

instance FromJSON ObservingAgentSpec where
    parseJSON = withObject "agent" $ \o -> ObservingAgentSpec
        <$> o .: "id" <*> o .: "observes"

instance FromJSON ExpectationSpec where
    parseJSON = withObject "expectation" $ \o -> ExpectationSpec
        <$> o .: "when" <*> o .: "expectation"

-- | Both input versions require exactly one formula field and retain its order.
parseFormulas :: Object -> Parser [(String, String)]
parseFormulas o = case (KeyMap.member "formula" o, KeyMap.member "formulas" o) of
    (True, False) -> do
        input <- o .: "formula"
        pure [("formula", input)]
    (False, True) -> do
        inputs <- o .: "formulas"
        when (null inputs) (fail "formulas: expected at least one formula")
        pure [("formulas[" ++ show index ++ "]", input) | (index, input) <- indexed inputs]
    (True, True) -> fail "Use either formula or formulas, not both"
    (False, False) -> fail "Expected formula or formulas"

instance FromJSON WorldSpec where
    parseJSON = withObject "world" $ \o -> WorldSpec
        <$> o .: "id"
        <*> (o .: "propositions" >>= mapM parsePropositionValue)
        <*> o .: "expectation"

-- | JSON needs quotes around names even though EPL syntax does not. Accept
-- legacy JSON integers too; a digit-only string denotes the same numbered atom.
-- Parsing a whole atomic formula keeps naming rules consistent with the REPL.
parsePropositionValue :: Value -> Parser Proposition
parsePropositionValue value@(Number _) = P <$> parseJSON value
parsePropositionValue value@(String _) = do
    input <- parseJSON value
    case parseEPL input of
        Right (ParsedPrp proposition) -> pure proposition
        _ -> fail "propositions: expected a lowercase proposition name or integer"
parsePropositionValue _ = fail "propositions: expected a name or integer"

instance FromJSON AgentSpec where
    parseJSON = withObject "agent" $ \o -> AgentSpec
        <$> o .: "id" <*> o .: "classes"

instance FromJSON ProtocolSpec where
    parseJSON = withObject "protocol model" $ \o -> ProtocolSpec
        <$> o .: "events" <*> o .: "agents"

instance FromJSON EventSpec where
    parseJSON = withObject "event" $ \o -> EventSpec
        <$> o .: "id" <*> o .: "protocol"

-- | Read a UTF-8 JSON file fully before decoding. File errors are returned as
-- Left, allowing the REPL to retain its previous model when loading fails.
loadModel :: FilePath -> IO (Either String LoadedModel)
loadModel path = do
    result <- tryIOError (BS.readFile path)
    case result of
        Left err -> pure (Left (path ++ ": " ++ show err))
        Right bytes -> decodeModel bytes

-- | Decode and validate a complete document. IO is needed only to contain
-- exceptions from the legacy observation and protocol parsers.
decodeModel :: BS.ByteString -> IO (Either String LoadedModel)
decodeModel bytes = case eitherDecodeStrict' bytes of
    Left err -> pure (Left err)
    Right (ExplicitInput spec) -> decodeExplicit spec
    Right (SymbolicInput spec) -> decodeSymbolic spec

decodeExplicit :: ModelSpec -> IO (Either String LoadedModel)
decodeExplicit spec = case validateStructure spec of
    Left err -> pure (Left err)
    Right () -> do
        expectations <- mapM parseExpectation (indexed (specWorlds spec))
        protocols <- mapM parseProtocol (Map.toList (specProtocols spec))
        pure $ do
            observations <- sequence expectations
            environment <- Map.fromList <$> sequence protocols
            let worlds = specWorlds spec
                agents = specAgents spec
                model = Mo (map worldId worlds) (map (Agt . agentId) agents)
                    [(worldId w, worldPropositions w) | w <- worlds]
                    (zip (map worldId worlds) observations)
                    [(Agt (agentId a), agentClasses a) | a <- agents]
            finishLoad (map (Agt . agentId) agents) environment (specFormulas spec)
                (Right . isTrueAt model (specActualWorld spec))

-- | Parse the same expression syntax, then construct BDDs without an explicit
-- world list. Validate the selected assignment before accepting any formulas.
decodeSymbolic :: SymbolicSpec -> IO (Either String LoadedModel)
decodeSymbolic spec = case validateProtocols agents (symbolicProtocols spec) of
    Left err -> pure (Left err)
    Right () -> do
        expectations <- mapM parseGuardedExpectation (indexed (symbolicExpectations spec))
        protocols <- mapM parseProtocol (Map.toList (symbolicProtocols spec))
        pure $ do
            constraint <- parseCondition "constraint" (symbolicConstraint spec)
            propositions <- mapM parseDefinition (Map.toList (symbolicPropositions spec))
            guards <- sequence expectations
            environment <- Map.fromList <$> sequence protocols
            model <- first symbolicError $ Symbolic.compileStateModel Symbolic.StateModelSpec
                { Symbolic.stateVariables = symbolicVariables spec
                , Symbolic.stateConstraint = constraint
                , Symbolic.statePropositions = propositions
                , Symbolic.stateAgents = [(Agt agent, observed)
                    | ObservingAgentSpec agent observed <- symbolicAgents spec]
                , Symbolic.stateExpectations = guards
                }
            let check = first symbolicError . Symbolic.isTrueAtState model
                    (Map.toList (symbolicActualState spec))
            _ <- check Top
            finishLoad (map Agt agents) environment (symbolicFormulas spec) check
  where
    agents = [agent | ObservingAgentSpec agent _ <- symbolicAgents spec]
    parseDefinition (name, input) = do
        let field = "propositions[" ++ show name ++ "]"
        proposition <- case parseEPL name of
            Right (ParsedPrp atom) -> Right atom
            _ -> Left (field ++ ": expected a proposition name or integer")
        condition <- parseCondition field input
        pure (proposition, condition)
    parseGuardedExpectation (index, ExpectationSpec guard expression) = do
        let field = "expectations[" ++ show index ++ "]"
        parsed <- parseExpression (field ++ ".expectation") parseObExpr expression
        pure $ (,) <$> parseCondition (field ++ ".when") guard <*> parsed

-- | Reuse EPL parsing for conditions. The symbolic builder rejects modalities
-- and names that are not declared state variables.
parseCondition :: String -> String -> Either String (EPLForm Int)
parseCondition field input = do
    parsed <- first ((prefix ++) . show) (parseEPL input)
    first ((prefix ++) . show) (resolveEPL Map.empty parsed)
  where
    prefix = field ++ ": "

symbolicError :: Symbolic.SymbolicError -> String
symbolicError (Symbolic.InvalidModel message) = message
symbolicError err = show err

-- | Validate every formula before returning the loaded model. Keep its input
-- spelling and result together so repeated formulas remain in file order.
finishLoad :: [Agent] -> ProtocolEnv -> [(String, String)]
    -> (EPLForm Int -> Either String Bool) -> Either String LoadedModel
finishLoad agents environment inputs check = do
    results <- mapM (\(field, input) -> do
        formula <- resolveFormula field agents environment input
        result <- first ((field ++ ": ") ++) (check formula)
        pure (input, result)) inputs
    pure (LoadedModel agents environment results check)

-- | Check each file formula at the selected world, retaining input order and
-- duplicates. All formulas have been validated before a LoadedModel is returned.
checkLoadedFormulas :: LoadedModel -> [(String, Bool)]
checkLoadedFormulas (LoadedModel _ _ results _) = results

-- | Check another formula against the same original model and world. Public
-- observations and updates inside a formula do not mutate the REPL's model.
checkFormula :: LoadedModel -> String -> Either String Bool
checkFormula (LoadedModel agents environment _ check) input = do
    formula <- resolveFormula "formula" agents environment input
    check formula

-- | Parse, check all knowledge-agent references (even in unreachable Boolean
-- branches), and resolve named protocols and selected events before evaluation.
resolveFormula :: String -> [Agent] -> ProtocolEnv -> String -> Either String (EPLForm Int)
resolveFormula field agents environment input = do
    parsed <- first ((prefix ++) . show) (parseEPL input)
    mapM_ checkAgent (nub (formulaAgents parsed))
    first ((prefix ++) . show) (resolveEPL environment parsed)
  where
    prefix = field ++ ": "
    checkAgent agent = unless (agent `elem` agents)
        (Left (prefix ++ "unknown agent " ++ show agent))

-- | Collect agents from every formula branch, including nested modalities.
formulaAgents :: ParsedFormula -> [Agent]
formulaAgents ParsedTop = []
formulaAgents (ParsedPrp _) = []
formulaAgents (ParsedNg f) = formulaAgents f
formulaAgents (ParsedConj fs) = concatMap formulaAgents fs
formulaAgents (ParsedDisj fs) = concatMap formulaAgents fs
formulaAgents (ParsedKn agent f) = agent : formulaAgents f
formulaAgents (ParsedPO _ f) = formulaAgents f
formulaAgents (ParsedPU _ f) = formulaAgents f

-- | Establish complete tables and partitions before using partial core
-- lookups. Equal sorted lists enforce coverage and exclude repeated members.
validateStructure :: ModelSpec -> Either String ()
validateStructure spec = do
    when (null worlds) (Left "worlds: expected at least one world")
    unique "worlds.id" worlds
    unless (specActualWorld spec `elem` worlds)
        (Left "actual_world: world does not exist")
    validateAgents "agents" worlds (specAgents spec)
    validateProtocols (map agentId (specAgents spec)) (specProtocols spec)
  where
    worlds = map worldId (specWorlds spec)

-- | Both input versions use the same finite protocol models and agent IDs.
validateProtocols :: [Int] -> Map.Map String ProtocolSpec -> Either String ()
validateProtocols agents = mapM_ validateProtocol . Map.toList
  where
    validateProtocol (name, protocol) = do
        let field = "protocols[" ++ show name ++ "]"
            events = map eventId (protocolEvents protocol)
        when (null events) (Left (field ++ ".events: expected at least one event"))
        unique (field ++ ".events.id") events
        validateAgents (field ++ ".agents") events (protocolAgents protocol)
        unless (sort (map agentId (protocolAgents protocol)) == sort agents)
            (Left (field ++ ".agents: must match the model's agents"))

-- | Require unique agent identifiers and nonempty, disjoint classes covering
-- exactly the supplied domain. A model may have no agents.
validateAgents :: String -> [Int] -> [AgentSpec] -> Either String ()
validateAgents field domain agents = do
    unique (field ++ ".id") (map agentId agents)
    mapM_ validatePartition (indexed agents)
  where
    validatePartition (index, agent) = do
        let classes = agentClasses agent
            location = field ++ "[" ++ show index ++ "].classes"
        when (any null classes) (Left (location ++ ": classes must be nonempty"))
        unless (sort (concat classes) == sort domain)
            (Left (location ++ ": every world/event must occur exactly once"))

-- | Reject duplicate identifiers before association lists or maps hide them.
unique :: String -> [Int] -> Either String ()
unique field values = unless (length (nub values) == length values)
    (Left (field ++ ": duplicate identifier"))

-- | Zero-based indices match JSON array positions in diagnostics.
indexed :: [a] -> [(Int, a)]
indexed = zip [0..]

-- | Initial expectations must have a nonempty language; epsilon is allowed.
-- Use the legacy parser unchanged, preserving input @ for empty and $ for epsilon.
parseExpectation :: (Int, WorldSpec) -> IO (Either String ObExpr)
parseExpectation (index, world) = do
    let field = "worlds[" ++ show index ++ "].expectation"
    result <- parseExpression field parseObExpr (worldExpectation world)
    pure $ do
        expression <- result
        when (obEmpty expression) (Left (field ++ ": expectation language is empty"))
        pure expression

-- | Parse every event, including unused events. Empty protocol languages are
-- allowed: tests may fail, and the core handles inapplicable updates.
parseProtocol :: (String, ProtocolSpec) -> IO (Either String (String, PrtM Int))
parseProtocol (name, spec) = do
    expressions <- mapM parseEvent (indexed (protocolEvents spec))
    pure $ do
        protocols <- sequence expressions
        let events = map eventId (protocolEvents spec)
            agents = protocolAgents spec
        pure (name, Po events (map (Agt . agentId) agents) (zip events protocols)
            [(Agt (agentId a), agentClasses a) | a <- agents])
  where
    parseEvent (index, event) = parseExpression
        ("protocols[" ++ show name ++ "].events[" ++ show index ++ "].protocol")
        parsePrtExpr (eventProtocol event)

-- | Legacy parsers can throw ErrorCall, sometimes inside a lazy subtree.
-- Traversing the entire Show output forces every expression/test before the
-- handler returns. It is only a forcing traversal, not a display/parse round
-- trip. Asynchronous exceptions are not caught.
parseExpression :: Show a => String -> (String -> a) -> String -> IO (Either String a)
parseExpression field parser input = do
    let expression = parser input
    result <- try (evaluate (length (show expression))) :: IO (Either ErrorCall Int)
    pure $ case result of
        Left _ -> Left (field ++ ": invalid expression")
        Right _ -> Right expression
