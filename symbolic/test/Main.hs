-- | Semantic regressions and exhaustive small-model comparisons with the
-- explicit evaluator. These tests import handwritten modules only, so they
-- can also be run through GHCi without invoking Alex or Happy.
module Main (main) where

import Data.Either (isLeft)
import Data.Bits (testBit)
import Data.List (nub, sort)
import BoolForm (Proposition(..), BForm(..))
import EPLSyntax (EPLForm(..), PrtM(..))
import qualified EPLMC as Explicit
import qualified EPLSymbolic as Symbolic
import ObExpr (ObExpr(..))
import ObNFA (nfaBackend, nfaTransitions, nfaStateMembers, nfaFinalState)
import qualified Observation as Obs
import PrtExpr (PrtExpr(..))
import Util (Agent(..))

main :: IO ()
main = case [label | (label, passed) <- checks, not passed] of
    [] -> putStrLn (show (length checks) ++ " symbolic regression cases passed")
    failures -> ioError (userError (unlines failures))

checks :: [(String, Bool)]
checks = semanticChecks ++ observationChecks ++ nfaReaderChecks
    ++ validationChecks ++ staticComparisons ++ dynamicComparisons
    ++ stateComparisons ++ stateValidation

p, q :: Proposition
p = NamedProp "door_open"
q = P 7

agent, otherAgent :: Agent
agent = Agt 1
otherAgent = Agt (-2)

a, b, c, choice :: ObExpr
a = ObLit "A"
b = ObLit "B"
c = ObLit "C"
choice = ObAlt a b

falsehood, knowsP :: EPLForm Int
falsehood = Disj []
knowsP = Kn agent (Prp p)

one :: ObExpr -> Explicit.EpExpM Int
one expression = Explicit.Mo [17] [agent] [(17, [p])]
    [(17, expression)] [(agent, [[17]])]

two :: ObExpr -> ObExpr -> Explicit.EpExpM Int
two left right = Explicit.Mo [-5, 83] [agent] [(-5, [p]), (83, [])]
    [(-5, left), (83, right)] [(agent, [[-5, 83]])]

worldsOf :: Explicit.EpExpM Int -> [Int]
worldsOf (Explicit.Mo worlds _ _ _ _) = worlds

-- | Hand-calculated expected sets also guard against both implementations
-- accidentally agreeing on the same incorrect semantic convention.
expect :: String -> Explicit.EpExpM Int -> EPLForm Int -> [Int] -> (String, Bool)
expect label model formula expected = (label,
    (Symbolic.compileModel model >>= \compiled -> Symbolic.satisfyingWorlds compiled formula) == Right expected
    && [world | world <- worldsOf model, Explicit.isTrueAt model world formula] == expected)

semanticChecks :: [(String, Bool)]
semanticChecks =
    [ expect "singleton uses zero world bits" (one a) (Conj []) [17]
    , expect "empty disjunction" (one a) falsehood []
    , expect "unknown proposition is false" (one a) (Prp q) []
    , expect "same valuation does not merge different expectations" sameFacts
          (PO a falsehood) [83]
    , expect "knowledge evaluates observations at alternative worlds" (two choice a)
          (Kn agent (PO a (Prp p))) []
    , expect "proper expectation prefixes are feasible" (one (ObCat a b))
          (PO a falsehood) []
    , expect "observation must accept the entire word" (one a)
          (PO (ObCat a b) falsehood) [17]
    , expect "epsilon keeps the current epistemic domain" (two choice a)
          (PO ObEps knowsP) []
    , expect "empty observation language is vacuous" (two choice a)
          (PO ObDel falsehood) [-5, 83]
    , expect "infeasible observation is vacuous only at affected worlds" (two a b)
          (PO a falsehood) [83]
    , expect "all alternatives affect knowledge" (two choice a)
          (PO choice knowsP) []
    , expect "observation can reveal a proposition" (two choice a)
          (PO b knowsP) [-5, 83]
    , expect "residual vectors preserve other-world future behaviour" futureBranching
          (PO choice (PO c knowsP)) []
    , expect "same surviving domain can have different residuals" (one acceptingFutures)
          (PO choice (PO c falsehood)) []
    , expect "neither accepting residual can be discarded" (one acceptingFutures)
          (PO choice (Ng (PO c falsehood))) []
    , expect "star includes epsilon" (two (ObStar a) ObEps)
          (PO (ObStar a) knowsP) []
    , expect "star reaches a fixed residual configuration" (two (ObStar a) ObEps)
          (PO (ObCat a (ObStar a)) knowsP) [-5, 83]
    , expect "nested stars retain live expectations" (two (ObStar a) ObEps)
          (PO a (PO (ObStar a) knowsP)) [-5, 83]
    , expect "epsilon cycles terminate" (one a)
          (PO (ObStar ObEps) falsehood) []
    , expect "star of empty language admits epsilon" (one a)
          (PO (ObStar ObDel) falsehood) []
    , expect "whole event labels remain atomic" (one (ObLit "Bell"))
          (PO (ObCat (ObLit "B") (ObLit "ell")) falsehood) [17]
    , expect "protocol test removes failing worlds" (two choice a)
          (PU (testProtocol, -9) knowsP) [-5, 83]
    , expect "disabled protocol event is vacuous" (two choice a)
          (PU (testProtocol, -9) falsehood) [83]
    , expect "installation replaces rather than intersects expectations" (one a)
          (PU (replacement, 4) (PO b falsehood)) []
    , expect "old expectation is absent after replacement" (one a)
          (PU (replacement, 4) (PO a falsehood)) [17]
    , expect "protocol after observation retains the restricted skeleton" (two choice a)
          (PO b (PU (replacement, 4) knowsP)) [-5, 83]
    , expect "indistinguishable protocol events retain uncertainty" (two choice a)
          (PU (eventProtocol [[-9, 12]], -9) knowsP) [83]
    , expect "distinguishable protocol events reveal facts" (two choice a)
          (PU (eventProtocol [[-9], [12]], -9) knowsP) [-5, 83]
    , expect "empty installed language disables every product world" (two a b)
          (PU (singleProtocol PtDel, 4) falsehood) [-5, 83]
    , expect "failed tests under star still admit epsilon" (two a b)
          (PU (singleProtocol (PtStar (PtTest (PrpB p))), 4) falsehood) []
    , expect "protocol test guards remain correlated" (two a b)
          (PU (singleProtocol (PtCat (PtTest (PrpB p)) (PtTest (BNeg (PrpB p)))), 4) falsehood)
          [-5, 83]
    , expect "negation is relative to the current domain" (two a b)
          (PO a (Ng (Prp p))) [83]
    , expect "agent-free models are supported" noAgents
          (PO a (Prp p)) [5]
    , ("point queries preserve original identifiers", case Symbolic.compileModel (two a b) of
          Left _ -> False
          Right compiled -> Symbolic.isTrueAt compiled (-5) (Prp p) == Right True
              && Symbolic.isTrueAt compiled 83 (Prp p) == Right False
              && Symbolic.isTrueAt compiled 0 Top == Left (Symbolic.UnknownWorld 0))
    , ("world sets carry their own original encoding", case Symbolic.compileModel (two a b) >>= \m -> Symbolic.satisfy m (Prp p) of
          Left _ -> False
          Right result -> Symbolic.worldSetMembers result == [-5]
              && Symbolic.memberWorld (-5) result == Right True
              && Symbolic.memberWorld 83 result == Right False
              && Symbolic.memberWorld 1 result == Left (Symbolic.UnknownWorld 1)
              && Symbolic.worldSetNodeCount result > 0)
    , ("24 protocol products stay symbolic", let
          protocol = Po [0, 1] [agent] [(0, PtLit "A"), (1, PtLit "A")]
              [(agent, [[0, 1]])]
          formula = iterate (PU (protocol, 0)) knowsP !! 24
          in (Symbolic.compileModel (two a b) >>= \m -> Symbolic.satisfyingWorlds m formula) == Right [])
    ]
  where
    sameFacts = Explicit.Mo [-5, 83] [agent] [(-5, [p]), (83, [p])]
        [(-5, a), (83, b)] [(agent, [[-5, 83]])]
    futureBranching = two (ObCat choice c) (ObAlt (ObCat a c) (ObCat b (ObLit "D")))
    acceptingFutures = ObAlt a (ObCat b (ObStar c))
    noAgents = Explicit.Mo [5] [] [(5, [p])] [(5, a)] []

testProtocol, replacement :: PrtM Int
testProtocol = Po [-9] [agent] [(-9, PtTest (PrpB p))] [(agent, [[-9]])]
replacement = singleProtocol (PtLit "B")

-- | Cases where changing observation history during a knowledge check, or
-- advancing different automata on different events, would change the answer.
observationChecks :: [(String, Bool)]
observationChecks =
    [ expect "knowledge holds observation history fixed"
          (one (ObAlt a (ObCat b (ObStar c))))
          (PO choice (Disj [Kn agent (PO c falsehood), Kn agent (Ng (PO c falsehood))])) [17]
    , expect "every world consumes the same observed event"
          (two (ObAlt (ObCat a c) (ObCat b (ObLit "D")))
               (ObAlt (ObCat a (ObLit "D")) (ObCat b c)))
          (PO choice (PO c knowsP)) [-5]
    , expect "all NFA runs remain available after an observation"
          (one (ObCat a (ObAlt b c)))
          (PO a (Conj [Ng (PO b falsehood), Ng (PO c falsehood)])) [17]
    , expect "protocol event bits stay separate from observation bits" (two choice a)
          (PO b (PU (copies, 2) (PU (copies, 9) knowsP))) [-5, 83]
    , expect "installation retains the worlds of each observation history" (two choice a)
          (PO choice (PU (copies, 2) (PO c knowsP))) []
    , ("long repeated observation has a feasible End", symbolicResult
          (PO (ObStar choice) (PO end falsehood)) == Right [])
    , ("unreachable End is not a counterexample", symbolicResult
          (PO (ObCat (ObStar b) end) falsehood) == Right [17])
    ]
  where
    copies = Po [2, 9, 30] [agent]
        [(2, PtLit "C"), (9, PtLit "C"), (30, PtLit "C")]
        [(agent, [[2, 9, 30]])]
    end = ObLit "End"
    -- End requires an A followed by 20 further A/B events.
    -- Different recent A/B strings give over a million distinct residuals.
    expectation = ObCat (ObStar choice) (ObCat a (foldr ObCat end (replicate 20 choice)))
    symbolicResult formula = Symbolic.compileModel (one expectation) >>= \model ->
        Symbolic.satisfyingWorlds model formula

-- | Check that the NFA readers used to build Boolean transitions agree with
-- the existing backend on whole active sets, including epsilon moves.
nfaReaderChecks :: [(String, Bool)]
nfaReaderChecks =
    [("NFA transition reader " ++ show index, and
        [ let (machine, states) = Obs.consume nfaBackend
                  (Obs.compileResidual nfaBackend expression) word
              members = nfaStateMembers states
              next = Obs.advance nfaBackend machine states symbol
              targets = sort (nub [target | (source, target) <- nfaTransitions machine symbol,
                  source `elem` members])
          in targets == nfaStateMembers next
             && (nfaFinalState machine `elem` members) == Obs.acceptsEmpty nfaBackend machine states
             && null members == Obs.isEmpty nfaBackend machine states
        | word <- wordsToCheck, symbol <- ["A", "B", "Bell", "#", "Unknown"]])
    | (index, expression) <- zip [0 :: Int ..] expressions]
  where
    expressions = [ObDel, ObEps, a, choice, ObCat a b, ObStar choice, ObStar ObEps,
        ObAlt (ObCat (ObStar a) ObDel) b, ObLit "Bell", ObLit "#"]
    wordsToCheck = concat [sequence (replicate size ["A", "B"]) | size <- [0..3]]
        ++ [["Bell"], ["#"]]

singleProtocol :: PrtExpr -> PrtM Int
singleProtocol expression = Po [4] [agent] [(4, expression)] [(agent, [[4]])]

eventProtocol :: [[Int]] -> PrtM Int
eventProtocol classes = Po [-9, 12] [agent]
    [(-9, PtTest (PrpB p)), (12, PtTest (BNeg (PrpB p)))] [(agent, classes)]

validationChecks :: [(String, Bool)]
validationChecks =
    [ invalid "empty input model" (Explicit.Mo [] [] [] [] [])
    , invalid "duplicate world identifiers" (Explicit.Mo [0, 0] [] [(0, [])] [(0, a)] [])
    , invalid "missing valuation" (Explicit.Mo [0] [] [] [(0, a)] [])
    , invalid "duplicate valuation" (Explicit.Mo [0] [] [(0, []), (0, [])] [(0, a)] [])
    , invalid "extraneous valuation" (Explicit.Mo [0] [] [(0, []), (1, [])] [(0, a)] [])
    , invalid "missing expectation" (Explicit.Mo [0] [] [(0, [])] [] [])
    , invalid "empty initial expectation" (Explicit.Mo [0] [] [(0, [])] [(0, ObDel)] [])
    , invalid "duplicate agents" (Explicit.Mo [0] [agent, agent] [(0, [])] [(0, a)] [(agent, [[0]])])
    , invalid "missing relation" (Explicit.Mo [0] [agent] [(0, [])] [(0, a)] [])
    , invalid "empty class" (Explicit.Mo [0] [agent] [(0, [])] [(0, a)] [(agent, [[], [0]])])
    , invalid "overlapping classes" (Explicit.Mo [0] [agent] [(0, [])] [(0, a)] [(agent, [[0], [0]])])
    , invalid "unknown class member" (Explicit.Mo [0] [agent] [(0, [])] [(0, a)] [(agent, [[0, 1]])])
    , formulaError "unknown agent" (Kn otherAgent Top) (Symbolic.UnknownAgent otherAgent)
    , formulaError "validate even impossible observation bodies" (PO ObDel (Kn otherAgent Top))
          (Symbolic.UnknownAgent otherAgent)
    , formulaError "unknown designated event" (PU (replacement, 100) Top)
          (Symbolic.UnknownProtocolEvent 100)
    , badProtocol "empty event model" (Po [] [agent] [] [(agent, [])])
    , badProtocol "duplicate event identifiers" (Po [4, 4] [agent] [(4, PtEps)] [(agent, [[4]])])
    , badProtocol "protocol agent mismatch" (Po [4] [] [(4, PtEps)] [])
    , badProtocol "missing event expression" (Po [4] [agent] [] [(agent, [[4]])])
    , badProtocol "incomplete event partition" (Po [4, 5] [agent] [(4, PtEps), (5, PtEps)] [(agent, [[4]])])
    , badProtocol "overlapping event partition" (Po [4] [agent] [(4, PtEps)] [(agent, [[4], [4]])])
    ]
  where
    invalid label model = (label, isLeft (Symbolic.compileModel model))
    formulaError label formula expected = (label,
        (Symbolic.compileModel (one a) >>= \m -> Symbolic.isTrueAt m 17 formula) == Left expected)
    badProtocol label protocol = (label, case Symbolic.compileModel (one a) >>= \m ->
            Symbolic.isTrueAt m 17 (PU (protocol, 4) Top) of
        Left (Symbolic.InvalidProtocol _) -> True
        _ -> False)

-- | Exhaust all valuations of p and all partitions for one agent on up to
-- three worlds. A second agent sees every world. Three worlds exercise unused
-- binary encodings; noncontiguous identifiers exercise the conversion boundary.
staticComparisons :: [(String, Bool)]
staticComparisons =
    [ agrees ("static model " ++ show index ++ ", formula " ++ show number) model formula
    | (index, model) <- zip [0 :: Int ..] models
    , (number, formula) <- zip [0 :: Int ..] formulas ]
  where
    models =
        [ Explicit.Mo worlds [agent, otherAgent]
              [(world, facts ++ [q | odd world]) | (world, facts) <- zip worlds valuations]
              [(world, a) | world <- worlds]
              [(agent, classes), (otherAgent, [worlds])]
        | count <- [1..3]
        , let worlds = take count [-7, 42, 105]
        , valuations <- sequence (replicate count [[], [p]])
        , classes <- partitionsOf worlds ]
    atoms = [Top, falsehood, Prp p, Prp q, Prp (NamedProp "absent")]
    formulas = atoms ++ map Ng atoms ++ map (Kn agent) atoms
        ++ [Kn otherAgent (Kn agent formula) | formula <- atoms]
        ++ [Kn agent (Ng (Kn otherAgent formula)) | formula <- atoms]
        ++ [Conj [], Disj [], Conj [Prp p, Ng (Prp q)], Disj [Prp p, Kn agent (Prp q)]]

-- | All set partitions, with one representative ordering of their blocks.
partitionsOf :: [a] -> [[[a]]]
partitionsOf [] = [[]]
partitionsOf (x : xs) = concatMap insert (partitionsOf xs)
  where
    insert blocks = ([x] : blocks) :
        [prefix ++ ((x : block) : suffix)
        | index <- [0 .. length blocks - 1]
        , let (prefix, rest) = splitAt index blocks
        , block : suffix <- [rest]]

-- | Include cyclic languages, guarded protocol alternatives/concatenations,
-- three-event encodings, and nested installations that append multiple bit
-- blocks. Comparison is against the independent explicit world/product layer.
dynamicComparisons :: [(String, Bool)]
dynamicComparisons =
    [ agrees ("dynamic model " ++ show index ++ ", formula " ++ show number) model formula
    | (index, model) <- zip [0 :: Int ..] models
    , (number, formula) <- zip [0 :: Int ..] formulas ]
    ++ [agrees ("two-agent protocol " ++ show index) multiAgentModel formula
       | (index, formula) <- zip [0 :: Int ..] multiAgentFormulas]
  where
    expressions = [ObEps, a, b, choice, ObCat a b, ObStar a, ObStar choice,
        ObAlt a (ObCat b (ObStar c))]
    models = [two left right | left <- expressions, right <- expressions]
    observationFormulas =
        [PO expression body | expression <- [ObDel, ObEps, a, b, choice, ObStar a, ObStar choice]
            , body <- [falsehood, knowsP, Ng knowsP, PO b knowsP]]
    protocol = Po [-9, 4, 27] [agent]
        [(-9, PtAlt (PtCat (PtTest (PrpB p)) (PtLit "A")) (PtLit "B")),
         (4, PtStar (PtTest (BNeg (PrpB p)))),
         (27, PtCat (PtTest (BNeg (PrpB p))) (PtLit "A"))]
        [(agent, [[-9, 27], [4]])]
    protocolFormulas = [PU (protocol, event) body
        | event <- [-9, 4, 27]
        , body <- [falsehood, knowsP, PO choice knowsP, PO (ObStar a) (Ng knowsP),
            PU (protocol, 4) (Kn agent (PO ObEps (Prp p)))]]
    formulas = observationFormulas ++ protocolFormulas ++
        [ PO choice (PU (protocol, -9) (PO (ObStar b) knowsP))
        , Kn agent (PU (protocol, 27) (PO a falsehood))
        , Ng (PU (protocol, 27) (Ng (PO a falsehood)))
        , Conj [PU (protocol, -9) knowsP, PU (replacement, 4) (Ng knowsP)] ]
    multiAgentModel = Explicit.Mo [-8, 4, 91] [agent, otherAgent]
        [(-8, [p, q]), (4, [p]), (91, [q])]
        [(-8, choice), (4, ObStar a), (91, b)]
        [(agent, [[-8, 91], [4]]), (otherAgent, [[-8, 4], [91]])]
    multiProtocol = Po [2, 9, 30] [agent, otherAgent]
        [(2, PtTest (BOr (PrpB p) (PrpB q))),
         (9, PtCat (PtTest (BAnd (PrpB p) (BNeg (PrpB q)))) (PtLit "A")),
         (30, PtAlt (PtTest (BNeg (PrpB p))) (PtLit "B"))]
        [(agent, [[2, 30], [9]]), (otherAgent, [[2, 9], [30]])]
    multiAgentFormulas = [PU (multiProtocol, event) body
        | event <- [2, 9, 30]
        , body <- [Kn agent (Kn otherAgent (Prp p)),
            PO choice (Kn otherAgent (Prp q)),
            PU (multiProtocol, 9) (PO a (Kn agent (Prp p))),
            Kn agent (PU (multiProtocol, 30) (PO b (Prp q)))]]

agrees :: String -> Explicit.EpExpM Int -> EPLForm Int -> (String, Bool)
agrees label model formula = (label, case Symbolic.compileModel model >>= \m -> Symbolic.satisfy m formula of
    Left _ -> False
    Right result -> Symbolic.worldSetMembers result ==
        [world | world <- worldsOf model, Explicit.isTrueAt model world formula])

-- | Direct descriptions and explicit lists denote the same worlds. The hidden
-- variable changes expectations without changing p, including after nesting.
stateComparisons :: [(String, Bool)]
stateComparisons =
    [("direct state " ++ show (observed, restricted, variant, number, world),
        case Symbolic.compileStateModel spec of
            Left _ -> False
            Right model -> Symbolic.isTrueAtState model (assignment world) formula
                == Right (Explicit.isTrueAt explicit world formula))
    | observed <- [[], ["x"], ["hidden"], ["x", "hidden"]]
    , restricted <- [False, True]
    , (variant, (left, right)) <- zip [0 :: Int ..]
        [(a, b), (choice, a), (ObStar choice, ObEps), (ObCat choice c, ObCat a c)]
    , let domain = if restricted then Disj [var "x", var "hidden"] else Top
          worlds = [w | w <- [0..3], not restricted || w /= 0]
          spec = Symbolic.StateModelSpec ["x", "hidden"] domain [(p, var "x")]
              [(agent, observed)] [(var "hidden", left), (Ng (var "hidden"), right)]
          explicit = Explicit.Mo worlds [agent]
              [(w, [p | testBit w 0]) | w <- worlds]
              [(w, if testBit w 1 then left else right) | w <- worlds]
              [(agent, [[w | w <- worlds, key w == signature]
                       | signature <- nub (map key worlds)])]
          key w = [value | (name, value) <- assignment w, name `elem` observed]
    , (number, formula) <- zip [0 :: Int ..]
        [Prp p, knowsP, Ng knowsP, PO choice knowsP, PO (ObStar choice) (PO c knowsP),
         Kn agent (PO a (Prp p)), PU (testProtocol, -9) knowsP,
         PO choice (PU (replacement, 4) (PO b knowsP)),
         PU (eventProtocol [[-9, 12]], -9) (PO ObEps knowsP),
         PU (replacement, 4) (PU (testProtocol, -9) (PO b knowsP))]
    , world <- worlds]
  where
    assignment w = [("x", testBit w 0), ("hidden", testBit w 1)]

var :: String -> EPLForm Int
var = Prp . NamedProp

stateValidation :: [(String, Bool)]
stateValidation =
    [ bad "duplicate variables" base { Symbolic.stateVariables = ["x", "x"] }
    , bad "invalid variable" base { Symbolic.stateVariables = ["X"] }
    , bad "unknown constraint name" base { Symbolic.stateConstraint = var "absent" }
    , bad "validate skipped branch" base { Symbolic.stateConstraint = Disj [Top, var "absent"] }
    , bad "reject modal condition" base { Symbolic.stateConstraint = Kn agent Top }
    , bad "reject numeric condition" base { Symbolic.stateConstraint = Prp (P 1) }
    , bad "empty valid domain" base { Symbolic.stateConstraint = falsehood }
    , bad "unknown proposition variable" base { Symbolic.statePropositions = [(p, var "absent")] }
    , bad "duplicate propositions" base { Symbolic.statePropositions = [(p, Top), (p, Top)] }
    , bad "unknown observed variable" base { Symbolic.stateAgents = [(agent, ["absent"])] }
    , bad "duplicate observed variable" base { Symbolic.stateAgents = [(agent, ["x", "x"])] }
    , bad "duplicate agents" base { Symbolic.stateAgents = [(agent, []), (agent, [])] }
    , bad "unknown expectation guard" base { Symbolic.stateExpectations = [(var "absent", a)] }
    , bad "overlapping expectations" base { Symbolic.stateExpectations = [(Top, a), (var "x", b)] }
    , bad "missing expectations" base { Symbolic.stateExpectations = [] }
    , bad "incomplete coverage" base { Symbolic.stateExpectations = [(var "x", a)] }
    , bad "empty language" base { Symbolic.stateExpectations = [(Top, ObDel)] }
    , ("coverage ignores invalid worlds", succeeds base
          { Symbolic.stateConstraint = var "x", Symbolic.stateExpectations = [(var "x", a)] })
    , ("overlap outside domain allowed", succeeds base
          { Symbolic.stateConstraint = var "x", Symbolic.stateExpectations = [(Top, a), (Ng (var "x"), b)] })
    , ("zero variables describe one world", succeeds base
          { Symbolic.stateVariables = [], Symbolic.statePropositions = [], Symbolic.stateAgents = [] })
    , badAssignment "missing assignment" []
    , badAssignment "extra assignment" [("x", True), ("extra", False)]
    , badAssignment "duplicate assignment" [("x", True), ("x", False)]
    , ("assignment outside constraint", case Symbolic.compileStateModel base
          { Symbolic.stateConstraint = var "x" } of
          Left _ -> False
          Right model -> isLeft (Symbolic.isTrueAtState model [("x", False)] Top))
    , ("sets retain variable names", case Symbolic.compileStateModel base >>= \m -> Symbolic.satisfyStates m (Prp p) of
          Left _ -> False
          Right states -> Symbolic.memberState [("x", True)] states == Right True
              && Symbolic.memberState [("x", False)] states == Right False
              && isLeft (Symbolic.memberState [("wrong", True)] states))
    , ("direct queries validate unreachable formula branches", case Symbolic.compileStateModel base of
          Left _ -> False
          Right model -> Symbolic.isTrueAtState model [("x", True)] (PO ObDel (Kn otherAgent Top))
              == Left (Symbolic.UnknownAgent otherAgent))
    , ("70 variables remain implicit", let
          names = ["x" ++ show i | i <- [0 :: Int .. 69]]
          spec = Symbolic.StateModelSpec names Top [(p, var "x0")]
              [(agent, [])] [(var "x0", b), (Ng (var "x0"), a)]
          in (Symbolic.compileStateModel spec >>= \m -> Symbolic.isTrueAtState m
              [(name, True) | name <- names] (Conj [Ng knowsP, PO b knowsP])) == Right True)
    ]
  where
    base = Symbolic.StateModelSpec ["x"] Top [(p, var "x")] [(agent, [])] [(Top, a)]
    bad label spec = (label, isLeft (Symbolic.compileStateModel spec))
    succeeds spec = case Symbolic.compileStateModel spec of Left _ -> False; Right _ -> True
    badAssignment label assignment = (label, case Symbolic.compileStateModel base of
        Left _ -> False
        Right model -> isLeft (Symbolic.isTrueAtState model assignment Top))
