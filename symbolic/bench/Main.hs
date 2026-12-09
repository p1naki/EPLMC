-- | One benchmark per process. Construction is forced before query timing;
-- the explicit public API includes its NFA compilation in query time.
module Main (main) where

import Control.Exception (evaluate)
import Control.Monad (unless)
import Data.Bits (popCount, testBit)
import Data.List (intercalate)
import qualified Data.IntMap.Strict as IntMap
import qualified Data.Map.Strict as Map
import GHC.Clock (getMonotonicTimeNSec)
import GHC.Stats (getRTSStats, allocated_bytes, max_live_bytes)
import System.Environment (getArgs)
import System.Mem (performGC)
import Text.Printf (printf)
import BoolForm (Proposition(..))
import EPLSyntax (EPLForm(..), PrtM(..))
import qualified EPLMC as Explicit
import ObExpr (ObExpr(..))
import ObNFA (nfaStates, nfaTransitions)
import qualified Observation as Obs
import ObNFA (nfaBackend)
import PrtExpr (PrtExpr(..))
import Util (Agent(..))
import qualified EPLSymbolic.BDD as BDD
import qualified EPLSymbolic.Model as Model
import qualified EPLSymbolic.State as State
import EPLSymbolic.Evaluate (evaluateModel)

main :: IO ()
main = do
    args <- getArgs
    case args of
        [family, size, backend] -> run family (read size) backend
        _ -> ioError (userError "usage: paper-bench worlds|observations|protocols SIZE explicit|symbolic")

run :: String -> Int -> String -> IO ()
run family n backend = do
    let (spec, explicit, selected, formula, expected) = problem family n
    _ <- evaluate (length (show formula))
    performGC
    start <- getMonotonicTimeNSec
    (query, modelNodes) <- case backend of
        "symbolic" -> case State.compileStateModel spec of
            Left err -> ioError (userError (show err))
            Right (State.StateModel encoding model) -> do
                nodes <- evaluate (forceModel model)
                -- A selected-state cube restricts the same satisfaction set
                -- as isTrueAtState; internal access measures the result size.
                let point = BDD.conjunction
                        [if testBit selected index then BDD.variable bit
                         else BDD.difference BDD.true (BDD.variable bit)
                        | (index, (_, bit)) <- zip [0..] encoding]
                    query = do
                        let result = evaluateModel model formula
                        answer <- evaluate (BDD.intersection point result /= BDD.false)
                        count <- evaluate (BDD.nodeCount result)
                        pure (answer, count)
                pure (query, nodes)
        "explicit" -> do
            _ <- evaluate (forceExplicit explicit)
            pure (do answer <- evaluate (Explicit.isTrueAt explicit selected formula)
                     pure (answer, -1), -1)
        _ -> ioError (userError "unknown backend")
    built <- getMonotonicTimeNSec
    -- Sample the live constructed model while the query closure retains it.
    -- This GC is excluded from both reported timing intervals.
    performGC
    checking <- getMonotonicTimeNSec
    (answer, resultNodes) <- query
    finished <- getMonotonicTimeNSec
    unless (answer == expected) (ioError (userError "incorrect benchmark answer"))
    performGC
    stats <- getRTSStats
    let milliseconds a b = fromIntegral (b-a) / 1000000 :: Double
    putStrLn (intercalate ","
        [family, show n, backend, printf "%.6f" (milliseconds start built),
         printf "%.6f" (milliseconds checking finished), show answer, show modelNodes,
         show resultNodes, show (allocated_bytes stats), show (max_live_bytes stats)])

-- | Count component BDD nodes (not a shared global-node or peak-node count).
-- Force initial residuals and complete NFA transition tables as well.
forceModel :: Model.Model -> Int
forceModel model = machineWork `seq` sum (map BDD.nodeCount diagrams)
  where
    groups = Model.modelExpectations model
    diagrams = Model.modelDomain model : Map.elems (Model.modelValuations model)
        ++ Map.elems (Model.modelRelations model)
        ++ concat [[Model.groupWorlds g] ++ IntMap.elems (Model.groupResidual g) | g <- groups]
    machineWork = sum
        [sum (nfaStates machine) + sum [source + target
            | symbol <- Obs.alphabet nfaBackend machine
            , (source, target) <- nfaTransitions machine symbol]
        | group <- groups, let machine = Model.groupMachine group]

forceExplicit :: Explicit.EpExpM Int -> Int
forceExplicit (Explicit.Mo worlds agents valuations expectations relations) =
    sum worlds + length (show agents)
    + sum [world + length (show facts) | (world, facts) <- valuations]
    + sum [world + length (show expression) | (world, expression) <- expectations]
    + sum [sum (concat classes) | (_, classes) <- relations]

problem :: String -> Int -> (State.StateModelSpec, Explicit.EpExpM Int, Int, EPLForm Int, Bool)
problem "worlds" n = (spec, explicit, 1, formula, True)
  where
    names = ["x" ++ show i | i <- [0..n-1]]
    parity = parityOf (map (Prp . NamedProp) names)
    parityOf [] = Disj []
    parityOf [value] = value
    parityOf values = let (left, right) = splitAt (length values `div` 2) values
        in xor (parityOf left) (parityOf right)
    xor left right = Disj [Conj [left, Ng right], Conj [Ng left, right]]
    spec = State.StateModelSpec names Top [(p, parity)] [(agent, [])]
        [(parity, bell), (Ng parity, knock)]
    count = 2 ^ n
    worlds = [0..count-1]
    hasP w = odd (popCount w)
    explicit = Explicit.Mo worlds [agent] [(w, [p | hasP w]) | w <- worlds]
        [(w, if hasP w then bell else knock) | w <- worlds] [(agent, [worlds])]
    formula = Conj [Ng (Kn agent (Prp p)), PO bell (Kn agent (Prp p))]
problem "observations" n = (spec, explicit, 1, formula, True)
  where
    choice = ObAlt (ObLit "A") (ObLit "B")
    expression end = ObCat (ObStar choice) (ObCat (ObLit "A")
        (foldr ObCat (ObLit end) (replicate n choice)))
    x = Prp (NamedProp "x")
    spec = State.StateModelSpec ["x"] Top [(p, x)] [(agent, [])]
        [(x, expression "End"), (Ng x, expression "Stop")]
    explicit = Explicit.Mo [0,1] [agent] [(0, []), (1, [p])]
        [(0, expression "Stop"), (1, expression "End")] [(agent, [[0,1]])]
    formula = PO (ObStar choice) (PO (ObLit "End") (Kn agent (Prp p)))
problem "protocols" n = (spec, explicit, 1, formula, True)
  where
    spec = State.StateModelSpec ["x"] Top [(p, Prp (NamedProp "x"))]
        [(agent, [])] [(Top, bell)]
    explicit = Explicit.Mo [0,1] [agent] [(0, []), (1, [p])]
        [(0, bell), (1, bell)] [(agent, [[0,1]])]
    protocol = Po [0,1] [agent] [(0, PtLit "Bell"), (1, PtLit "Bell")]
        [(agent, [[0,1]])]
    formula = iterate (PU (protocol, 0)) (Ng (Kn agent (Prp p))) !! n
problem _ _ = error "unknown benchmark family"

p :: Proposition
p = NamedProp "p"
agent :: Agent
agent = Agt 1
bell, knock :: ObExpr
bell = ObLit "Bell"
knock = ObLit "Knock"
