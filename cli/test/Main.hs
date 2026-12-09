{-# LANGUAGE OverloadedStrings #-}
-- | End-to-end input cases: JSON decoding, validation, expression parsing,
-- and model checking. Fixtures stay in memory and produce no temporary files.
module Main (main) where

import Data.Aeson (Value(..), encode, object, toJSON, (.=))
import Data.Aeson.Key (Key)
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString.Lazy as BL
import Data.List (isInfixOf)
import System.Exit (exitFailure)

import ModelInput (decodeModel, loadModel, checkLoadedFormulas, checkFormula)

-- | Verify both positive and negative results, plus useful error locations.
data Expected = Result Bool | Results [(String, Bool)] | ErrorContaining String

-- | Report failed cases and return a nonzero exit status if any fail.
main :: IO ()
main = do
    outcomes <- mapM runCase (cases ++ symbolicCases)
    malformed <- decodeModel "{broken json"
    missingFile <- loadModel ""
    loaded <- decodeModel (BL.toStrict (encode (document [])))
    symbolic <- decodeModel (BL.toStrict (encode (symbolicDocument [])))
    let followups = case loaded of
            Left _ -> False
            Right model ->
                checkFormula model "know[1] 1" == Right False
                && checkFormula model "observe[B] know[1] 1" == Right True
                && checkFormula model "1" == Right True
                && isError (checkFormula model "false & know[99] 1")
                && isError (checkFormula model "know[")
        symbolicFollowups = case symbolic of
            Left _ -> False
            Right model -> checkFormula model "know[1] secret" == Right False
                && checkFormula model "update[reveal,0] observe[Bell] know[1] secret" == Right True
                && checkFormula model "know[1] secret" == Right False
                && isError (checkFormula model "true | know[99] secret")
        results = outcomes ++
            [ ("malformed JSON", isError malformed)
            , ("file read error", isError missingFile)
            , ("new formulas reuse the original model", followups)
            , ("symbolic follow-ups reuse the original model", symbolicFollowups)
            ]
        failures = [name | (name, passed) <- results, not passed]
    if null failures
        then putStrLn (show (length results) ++ " CLI input cases passed")
        else do
            mapM_ putStrLn failures
            exitFailure

-- | Decode the same bytes that a file would contain, then evaluate only a
-- successfully validated model. Left expectations match a diagnostic fragment.
runCase :: (String, Value, Expected) -> IO (String, Bool)
runCase (name, input, expected) = do
    loaded <- decodeModel (BL.toStrict (encode input))
    pure (name, case (loaded, expected) of
        (Right model, Result result) -> map snd (checkLoadedFormulas model) == [result]
        (Right model, Results results) -> checkLoadedFormulas model == results
        (Left message, ErrorContaining fragment) -> fragment `isInfixOf` message
        _ -> False)

-- | Cases exercise externally visible behavior rather than internal records.
cases :: [(String, Value, Expected)]
cases =
    [ ("observation establishes knowledge", document [], Result True)
    , ("named proposition from JSON", document
        [("worlds", namedWorlds ["door_open"] "Bell+Knock"), ("formula", "door_open")], Result True)
    , ("named event establishes knowledge", document
        [("worlds", namedWorlds ["door_open"] "Bell+Knock"), ("formula", "observe[Bell] know[1] door_open")], Result True)
    , ("observation does not assert a similarly named fact", document
        [("worlds", namedWorlds [] "Bell"), ("formula", "observe[Bell] bell")], Result False)
    , ("digits and underscores in names", document
        [("worlds", namedWorlds ["door_open2"] "DoorOpened_2"), ("formula", "observe[DoorOpened_2] door_open2")], Result True)
    , ("numeric proposition string remains compatible", document
        [("worlds", namedWorlds ["1"] "Bell"), ("formula", "1")], Result True)
    , ("uppercase proposition in JSON rejected", document
        [("worlds", namedWorlds ["Door_open"] "Bell")], ErrorContaining "propositions")
    , ("spaces in proposition name rejected", document
        [("worlds", namedWorlds ["door open"] "Bell")], ErrorContaining "propositions")
    , ("reserved proposition name rejected", document
        [("worlds", namedWorlds ["true"] "Bell")], ErrorContaining "propositions")
    , ("lowercase expectation event rejected", document
        [("worlds", namedWorlds ["door_open"] "bell")], ErrorContaining "expectation")
    , ("lowercase formula event rejected", document
        [("formula", "observe[bell] true")], ErrorContaining "formula")
    , ("uppercase formula proposition rejected", document
        [("formula", "Door_open")], ErrorContaining "formula")
    , ("whole event does not match two events", document
        [("worlds", namedWorlds [] "BellKnock"), ("formula", "observe[Bell.Knock] false")], Result True)
    , ("whole event matches itself", document
        [("worlds", namedWorlds [] "BellKnock"), ("formula", "observe[BellKnock] false")], Result False)
    , ("named fact in a protocol test", document
        [("worlds", namedWorlds ["door_open"] "Bell+Knock")
        ,("formula", "update[announcement,0] know[1] door_open")
        ,("protocols", object ["announcement" .= object
            ["events" .= [event "?door_open.Bell"], "agents" .= [agent 1 [[0]]]]])], Result True)
    , ("formula list preserves order, duplicates, and model", batch
        ["1", "know[1] 1", "observe[B] know[1] 1", "know[1] 1"], Results
        [("1", True), ("know[1] 1", False), ("observe[B] know[1] 1", True), ("know[1] 1", False)])
    , ("single formula list", batch ["false"], Results [("false", False)])
    , ("original formula whitespace retained", batch ["\n1\t"], Results [("\n1\t", True)])
    , ("empty formula list", batch [], ErrorContaining "formulas")
    , ("formulas must be an array", formulasDocument "1", ErrorContaining "formulas")
    , ("formula list entries must be strings", formulasDocument (toJSON [String "1", Number 1]), ErrorContaining "formulas[1]")
    , ("null formula list", formulasDocument Null, ErrorContaining "formulas")
    , ("null single formula", document [("formula", Null)], ErrorContaining "formula")
    , ("both formula fields rejected", document [("formulas", toJSON ["1" :: String])], ErrorContaining "not both")
    , ("invalid second formula location", batch ["1", "know["], ErrorContaining "formulas[1]")
    , ("unknown agent in second formula", batch ["1", "know[9] 1"], ErrorContaining "formulas[1]: unknown agent")
    , ("knowledge before observation", document [("formula", "know[1] 1")], Result False)
    , ("selected world is used", document [("actual_world", toJSON (1 :: Int)), ("formula", "1")], Result False)
    , ("unknown selected world", document [("actual_world", toJSON (9 :: Int))], ErrorContaining "actual_world")
    , ("unsupported version", document [("version", toJSON (3 :: Int))], ErrorContaining "version")
    , ("missing formula", Object (KeyMap.delete "formula" baseFields), ErrorContaining "formula")
    , ("wrong field type", document [("actual_world", "zero")], ErrorContaining "actual_world")
    , ("identifier overflow", document [("actual_world", toJSON (10 ^ (100 :: Int) :: Integer))], ErrorContaining "actual_world")
    , ("no worlds", document [("worlds", toJSON ([] :: [Value]))], ErrorContaining "worlds")
    , ("duplicate worlds", document [("worlds", toJSON [world 0 [1] "A", world 0 [] "B"])], ErrorContaining "worlds.id")
    , ("duplicate agents", document [("agents", toJSON [agent 1 [[0,1]], agent 1 [[0,1]]])], ErrorContaining "agents.id")
    , ("empty class", document [("agents", toJSON [agent 1 [[],[0,1]]])], ErrorContaining "classes")
    , ("overlapping classes", document [("agents", toJSON [agent 1 [[0,1],[1]]])], ErrorContaining "classes")
    , ("missing class member", document [("agents", toJSON [agent 1 [[0]]])], ErrorContaining "classes")
    , ("unknown class member", document [("agents", toJSON [agent 1 [[0,1,9]]])], ErrorContaining "classes")
    , ("empty expectation", document [("worlds", worldsWith "@")], ErrorContaining "worlds[0].expectation")
    , ("empty composite expectation", document [("worlds", worldsWith "A.@")], ErrorContaining "worlds[0].expectation")
    , ("epsilon expectation", document [("worlds", worldsWith "$"), ("formula", "observe[$] 1")], Result True)
    , ("malformed observation", document [("worlds", worldsWith "A+")], ErrorContaining "worlds[0].expectation")
    , ("invalid observation character", document [("worlds", worldsWith "#")], ErrorContaining "worlds[0].expectation")
    , ("unknown agent in skipped branch", document [("formula", "true | know[9] 1")], ErrorContaining "unknown agent")
    , ("malformed formula", document [("formula", "observe[")], ErrorContaining "formula")
    , ("unknown protocol", document [("formula", "update[absent,0] 1")], ErrorContaining "UnknownProtocol")
    , ("protocol test eliminates world", withProtocol "?1" "update[announcement,0] know[1] 1", Result True)
    , ("empty protocol is inapplicable", withProtocol "@" "update[announcement,0] false", Result True)
    , ("unknown selected event", withProtocol "?1" "update[announcement,9] 1", ErrorContaining "UnknownEvent")
    , ("lazy Boolean test failure", withProtocol "A.(?1&\n)" "true", ErrorContaining ".events[0].protocol")
    , ("mismatched protocol agents", document [("protocols", object
        ["announcement" .= object ["events" .= [event "?1"], "agents" .= [agent 2 [[0]]]]])], ErrorContaining "must match")
    , ("duplicate protocol events", document [("protocols", object
        ["announcement" .= object ["events" .= [event "A", event "B"], "agents" .= [agent 1 [[0]]]]])], ErrorContaining "events.id")
    ]

-- | The two-world example, with selected fields replaced for each case.
document :: [(Key, Value)] -> Value
document fields = Object (foldr (uncurry KeyMap.insert) baseFields fields)

-- | Use the new list field without retaining the legacy single-formula field.
-- The Value variant also permits intentionally malformed schema inputs.
batch :: [String] -> Value
batch = formulasDocument . toJSON

formulasDocument :: Value -> Value
formulasDocument inputs = Object
    (KeyMap.insert "formulas" inputs (KeyMap.delete "formula" baseFields))

baseFields :: KeyMap.KeyMap Value
baseFields = KeyMap.fromList
    [ ("version", toJSON (1 :: Int))
    , ("actual_world", toJSON (0 :: Int))
    , ("worlds", worldsWith "A+B")
    , ("agents", toJSON [agent 1 [[0,1]]])
    , ("formula", "observe[B] know[1] 1")
    ]

worldsWith :: String -> Value
worldsWith expectation = toJSON [world 0 [1] expectation, world 1 [] "A"]

world :: Int -> [Int] -> String -> Value
world identifier propositions expectation = object
    ["id" .= identifier, "propositions" .= propositions, "expectation" .= expectation]

-- | Named facts at world zero; world one has no facts and expects only Knock.
namedWorlds :: [String] -> String -> Value
namedWorlds propositions expectation = toJSON
    [ object ["id" .= (0 :: Int), "propositions" .= propositions, "expectation" .= expectation]
    , world 1 [] "Knock"
    ]

agent :: Int -> [[Int]] -> Value
agent identifier classes = object ["id" .= identifier, "classes" .= classes]

event :: String -> Value
event expression = object ["id" .= (0 :: Int), "protocol" .= expression]

withProtocol :: String -> String -> Value
withProtocol expression formula = document
    [ ("formula", toJSON formula)
    , ("protocols", object ["announcement" .= object
        ["events" .= [event expression], "agents" .= [agent 1 [[0]]]]])
    ]

isError :: Either a b -> Bool
isError (Left _) = True
isError (Right _) = False

-- | The four-world research example has an unobservable state variable that
-- changes expectations independently of the proposition being checked.
symbolicDocument :: [(Key, Value)] -> Value
symbolicDocument fields = Object (foldr (uncurry KeyMap.insert) symbolicFields fields)

symbolicFields :: KeyMap.KeyMap Value
symbolicFields = KeyMap.fromList
    [ ("version", toJSON (2 :: Int))
    , ("variables", toJSON ["secret_bit", "mode" :: String])
    , ("constraint", "true")
    , ("actual_state", object ["secret_bit" .= True, "mode" .= True])
    , ("propositions", object ["secret" .= ("secret_bit" :: String)])
    , ("agents", toJSON [object ["id" .= (1 :: Int), "observes" .= ([] :: [String])]])
    , ("expectations", toJSON [guarded "mode" "Tick*.Bell", guarded "~mode" "Tick*.Knock"])
    , ("formula", "update[reveal,0] observe[Bell] know[1] secret")
    , ("protocols", object ["reveal" .= object
        ["events" .= [object ["id" .= (0 :: Int), "protocol" .= ("?secret.Bell" :: String)],
                      object ["id" .= (1 :: Int), "protocol" .= ("?~secret.Knock" :: String)]],
         "agents" .= [agent 1 [[0,1]]]]])
    ]

guarded :: String -> String -> Value
guarded guard expression = object ["when" .= guard, "expectation" .= expression]

symbolicCases :: [(String, Value, Expected)]
symbolicCases =
    [ good "symbolic protocol and observation" [] True
    , good "observation alone does not reveal the secret" [("formula", "observe[Bell] know[1] secret")] False
    , good "indistinguishable protocol events" [("formula", "update[reveal,0] know[1] secret")] False
    , good "nested star, update and observation" [("formula", "observe[Tick*.Bell] update[reveal,0] observe[Bell] know[1] secret")] True
    , good "empty observation" [("formula", "observe[@] false")] True
    , good "epsilon observation" [("formula", "observe[$] secret")] True
    , good "state variable is not a proposition" [("formula", "mode")] False
    , good "selected state matters" [("actual_state", object ["secret_bit" .= False, "mode" .= True]), ("formula", "secret")] False
    , good "observed state variable gives knowledge" [("agents", toJSON [object ["id" .= (1 :: Int), "observes" .= ["secret_bit" :: String]]]), ("formula", "know[1] secret")] True
    , good "coverage only within domain" [("constraint", "mode"), ("expectations", toJSON [guarded "mode" "Bell"])] True
    , bad "duplicate variables" [("variables", toJSON ["mode", "mode" :: String])] "variables"
    , bad "invalid variable name" [("variables", toJSON ["Secret" :: String])] "variables"
    , bad "unknown constraint name" [("constraint", "absent")] "constraint"
    , bad "unknown name in skipped branch" [("constraint", "true | absent")] "constraint"
    , bad "modal constraint" [("constraint", "know[1] secret_bit")] "constraint"
    , bad "empty domain" [("constraint", "false")] "constraint"
    , bad "incomplete assignment" [("actual_state", object ["mode" .= True])] "actual_state"
    , bad "extra assignment" [("actual_state", object ["mode" .= True, "secret_bit" .= True, "extra" .= False])] "actual_state"
    , bad "assignment outside domain" [("constraint", "~mode")] "actual_state"
    , bad "non-Boolean assignment" [("actual_state", object ["mode" .= ("true" :: String), "secret_bit" .= True])] "actual_state"
    , bad "unknown proposition variable" [("propositions", object ["secret" .= ("absent" :: String)])] "propositions"
    , bad "bad proposition name" [("propositions", object ["Secret" .= ("mode" :: String)])] "propositions"
    , bad "unknown observed variable" [("agents", toJSON [object ["id" .= (1 :: Int), "observes" .= ["absent" :: String]]])] "agents[0].observes"
    , bad "duplicate observed variable" [("agents", toJSON [object ["id" .= (1 :: Int), "observes" .= ["mode", "mode" :: String]]])] "agents[0].observes"
    , bad "missing expectation coverage" [("expectations", toJSON [guarded "mode" "Bell"])] "expectations"
    , bad "overlapping expectations" [("expectations", toJSON [guarded "true" "Bell", guarded "mode" "Knock"])] "expectations[1].when"
    , bad "empty expectation language" [("expectations", toJSON [guarded "true" "@"]) ] "expectations[0].expectation"
    , bad "bad expectation syntax" [("expectations", toJSON [guarded "true" "Bell+"]) ] "expectations[0].expectation"
    , bad "unknown expectation variable" [("expectations", toJSON [guarded "absent" "Bell"]) ] "expectations[0].when"
    , bad "unknown formula agent" [("formula", "true | know[99] secret")] "formula: unknown agent"
    , bad "unknown formula protocol" [("formula", "update[absent,0] secret")] "UnknownProtocol"
    , bad "unknown formula event" [("formula", "update[reveal,99] secret")] "UnknownEvent"
    , bad "both formula fields" [("formulas", toJSON ["secret" :: String])] "not both"
    , ("symbolic list order, duplicates and original model", Object
          (KeyMap.insert "formulas" (toJSON ["secret", "know[1] secret", "secret" :: String])
              (KeyMap.delete "formula" symbolicFields)),
          Results [("secret", True), ("know[1] secret", False), ("secret", True)])
    ]
  where
    good name fields result = (name, symbolicDocument fields, Result result)
    bad name fields fragment = (name, symbolicDocument fields, ErrorContaining fragment)
