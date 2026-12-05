-- | Interactive model checking. Load a JSON model and formulas with :load,
-- then check further formulas against the same model and selected world.

module Main (main) where

import Data.Char (isSpace)
import Data.List (stripPrefix)
import System.Environment (getArgs)
import System.Exit (ExitCode(..), exitWith)
import System.IO (hFlush, hPutStrLn, isEOF, stderr, stdout)

import ModelInput (LoadedModel, loadModel, checkLoadedFormulas, checkFormula)

-- | Start with one hint, or show the full menu for -h/--help. Help flags still
-- enter the REPL; unsupported arguments report usage and exit with status 2.
main :: IO ()
main = do
    args <- getArgs
    case args of
        [] -> putStrLn ":help for help menu"
        ["-h"] -> printHelp
        ["--help"] -> printHelp
        _ -> do
            hPutStrLn stderr "Usage: eplmc [-h | --help]"
            exitWith (ExitFailure 2)
    repl Nothing

-- | Keep the last successfully loaded model until :q, :quit, or end of input.
-- Everything after ":load " is a file path, including spaces; relative paths
-- use the process's working directory. Failed loads retain the previous model.
repl :: Maybe LoadedModel -> IO ()
repl current = do
    putStr "eplmc> "
    hFlush stdout
    end <- isEOF
    if end
        then pure ()
        else do
            input <- getLine
            if input == ":q" || input == ":quit"
                then pure ()
                else case stripPrefix ":load " input of
                    Just path -> do
                        result <- loadModel path
                        case result of
                            Left err -> do
                                hPutStrLn stderr err
                                repl current
                            Right loaded -> do
                                mapM_ (uncurry printResult) (checkLoadedFormulas loaded)
                                repl (Just loaded)
                    Nothing -> do
                        if all isSpace input
                            then pure ()
                            else if input == ":help"
                                then printHelp
                            else if take 1 input == ":"
                                then hPutStrLn stderr "Unknown command. Use :help to see the commands."
                                else case current of
                                    Nothing -> hPutStrLn stderr "Load a model first with :load filename.json."
                                    Just loaded -> case checkFormula loaded input of
                                        Left err -> hPutStrLn stderr err
                                        Right result -> printResult input result
                        repl current

-- | One formula and result per line, separated by a literal tab. Replace
-- whitespace inside the formula with spaces so JSON tabs/newlines cannot
-- split the output into extra columns or lines. Parsing uses the original text.
printResult :: String -> Bool -> IO ()
printResult input result = putStrLn (map oneLine input ++ "\t" ++ show result)
  where
    oneLine c = if isSpace c then ' ' else c

-- | A short menu, requested with -h/--help at startup or :help in the REPL.
printHelp :: IO ()
printHelp = putStrLn (unlines
    [ "Usage: eplmc [-h | --help]"
    , "EPLMC commands:"
    , "  :load FILE  Load a JSON model and check its formulas."
    , "  FORMULA     Check a formula against the loaded model."
    , "  :help       Show this menu."
    , "  :q, :quit   Exit."
    , "Naming rules (case-sensitive):"
    , "  Propositions start lowercase: door_open, p2. Numeric IDs also work."
    , "  Events start uppercase: Bell, DoorOpened2."
    , "  After the first letter, names may contain letters, digits, or underscores."
    , "Formula example: observe[Bell] know[1] door_open"
    , "Example: :load examples/model.json"
    ])
