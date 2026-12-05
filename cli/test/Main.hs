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
    outcomes <- mapM runCase cases
    malformed <- decodeModel "{broken json"
    missingFile <- loadModel ""
    loaded <- decodeModel (BL.toStrict (encode (document [])))
    let followups = case loaded of
            Left _ -> False
            Right model ->
                checkFormula model "know[1] 1" == Right False
                && checkFormula model "observe[B] know[1] 1" == Right True
                && checkFormula model "1" == Right True
                && isError (checkFormula model "false & know[99] 1")
                && isError (checkFormula model "know[")
        results = outcomes ++
            [ ("malformed JSON", isError malformed)
            , ("file read error", isError missingFile)
            , ("new formulas reuse the original model", followups)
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
