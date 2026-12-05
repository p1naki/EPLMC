-- | Independent finite-language examples and semantic regressions for the
-- observation backend. Expected results use word membership and the journal's
-- model-update semantics, rather than NFA state numbering or traversal order.
module ObservationTests (observationChecks) where

import Data.List (stripPrefix)
import qualified Data.Map as Map
import qualified Data.Set as Set
import BoolForm (Proposition(..), BForm(..))
import ObExpr (ObExpr(..), ObservationWord, obEmpty, obNullable, obQ, makeObs)
import ObNFA (nfaBackend)
import qualified Observation as Obs
import PrtExpr (PrtExpr(..))
import Util (Agent(..))
import EPLSyntax
import EPLFormParser (parseEPL)
import EPLInput (resolveEPL)
import qualified EPLMC as MC

observationChecks :: [(String, Bool)]
observationChecks =
    [ ("NFA agrees with explicit finite languages", and
          [ accepts expression word == (map (:[]) word `Set.member` finiteLanguage expression)
          | expression <- finiteExpressions, word <- sampleWords ])
    , ("NFA epsilon cycles terminate", accepts (ObStar ObEps) ""
          && not (accepts (ObStar ObEps) "A"))
    , ("NFA star of empty language", accepts (ObStar ObDel) ""
          && not (accepts (ObStar ObDel) "A"))
    , ("NFA repeated alternatives", all (accepts (ObStar choice)) ["", "A", "B", "ABBA"]
          && not (accepts (ObStar choice) "ABC"))
    , ("NFA accepts literal hash without an internal marker", accepts (ObLit "#") "#"
          && not (accepts (ObLit "#") ""))
    , ("NFA removes an unproductive cycle", let expression = ObAlt (ObCat (ObStar a) ObDel) b
          in emptyAfter expression "A" && accepts expression "B")
    , ("NFA live prefix need not accept epsilon", not (emptyAfter (ObCat a b) "A")
          && not (accepts (ObCat a b) "A") && emptyAfter (ObCat a b) "B")
    , ("NFA consuming epsilon is identity", let (machine, state) = Obs.compileResidual nfaBackend choice
          in snd (Obs.consume nfaBackend (machine, state) []) == state)
    , ("NFA residuals agree with regex derivatives", and
          [ accepts expression word == obNullable (obQ expression (makeObs (map (:[]) word)))
          | expression <- finiteExpressions ++ [ObStar choice, ObCat (ObStar a) b]
          , word <- sampleWords ])
    , ("structural emptiness does not depend on simplification",
          obEmpty (ObCat (ObAlt ObDel ObDel) a) && not (obEmpty (ObStar ObDel)))
    , ("observation must accept the complete requested word",
          MC.isTrueAt (single a) 0 (PO (ObCat a b) falsehood))
    , ("feasible literal observation checks its body",
          not (MC.isTrueAt (single a) 0 (PO a falsehood)))
    , ("proper expectation prefix is observable",
          not (MC.isTrueAt (single (ObCat a b)) 0 (PO a falsehood)))
    , ("epsilon observation checks the original model",
          not (MC.isTrueAt branching 0 (PO ObEps knowsP)))
    , ("empty observation language is vacuous",
          MC.isTrueAt branching 0 (PO ObDel falsehood))
    , ("expectation accepting epsilon does not permit other words",
          MC.isTrueAt (single ObEps) 0 (PO a falsehood))
    , ("all worlds distinguish a from b",
          not (MC.isTrueAt branching 0 (PO choice knowsP)))
    , ("neither representative of a+b may be dropped",
          not (MC.isTrueAt branching 0 (PO choice (Ng knowsP))))
    , ("equivalent spelling cannot change the answer",
          not (MC.isTrueAt branching 0 (PO (ObAlt b a) knowsP)))
    , ("nested observations retain other-world residuals",
          not (MC.isTrueAt futureBranching 0 (PO choice (PO c knowsP))))
    , ("accepting states can have different future languages",
          not (MC.isTrueAt (single acceptingFutures) 0 (PO choice (PO c falsehood))))
    , ("all accepting residuals remain represented",
          not (MC.isTrueAt (single acceptingFutures) 0 (PO choice (Ng (PO c falsehood)))))
    , ("star explores epsilon as well as nonempty observations",
          not (MC.isTrueAt cycling 0 (PO (ObStar a) knowsP)))
    , ("star terminates while preserving knowledge after a",
          MC.isTrueAt cycling 0 (PO (ObCat a (ObStar a)) knowsP))
    , ("compiled residuals survive nested star modalities",
          MC.isTrueAt cycling 0 (PO a (PO (ObStar a) knowsP)))
    , ("knowledge can evaluate an observation at another world",
          not (MC.isTrueAt branching 0 (Kn (Agt 1) (PO a proposition))))
    , ("protocol test removes worlds where the test fails",
          MC.isTrueAt branching 0 (PU (testProtocol, 0) knowsP))
    , ("disabled protocol event is vacuous",
          MC.isTrueAt branching 1 (PU (testProtocol, 0) falsehood))
    , ("protocol installation replaces expectations",
          not (MC.isTrueAt (single a) 0 (PU (replacement, 0) (PO b falsehood)))
          && MC.isTrueAt (single a) 0 (PU (replacement, 0) (PO a falsehood)))
    , ("protocol installation after observation keeps the updated skeleton",
          MC.isTrueAt branching 0 (PO b (PU (replacement, 0) knowsP)))
    , ("event indistinguishability is preserved",
          not (MC.isTrueAt branching 0 (PU (eventProtocol [[0,1]], 0) knowsP)))
    , ("distinguishable events can reveal the proposition",
          MC.isTrueAt branching 0 (PU (eventProtocol [[0],[1]], 0) knowsP))
    , ("concrete derivative updates agree on surviving worlds",
          MC.isTrueAt (MC.updPO branching ["B"]) 0 knowsP
          && not (MC.isTrueAt (MC.updPO branching ["A"]) 0 knowsP))
    , ("long event is not a sequence of letters",
          acceptsEvents (ObLit "Bell") ["Bell"]
          && not (acceptsEvents (ObLit "Bell") ["B", "e", "l", "l"]))
    , ("event boundaries distinguish concatenations",
          acceptsEvents (ObCat (ObLit "A") (ObLit "BC")) ["A", "BC"]
          && not (acceptsEvents (ObCat (ObLit "A") (ObLit "BC")) ["AB", "C"]))
    , ("alternate finite-language backend gives the same semantics", and
          [ MC.isTrueAtWith finiteBackend branching 0 formula == expected
              && MC.isTrueAt branching 0 formula == expected
          | (formula, expected) <- finiteCases ])
    , ("parser to evaluator uses full-model observation checking",
          evaluatesInput branching "observe[A+B] know[1] 1" False
          && evaluatesInput branching "observe[B] know[1] 1" True
          && evaluatesInput (single a) "observe[A.B] false" True)
    ]
  where
    a = ObLit "A"
    b = ObLit "B"
    c = ObLit "C"
    choice = ObAlt a b
    proposition = Prp (P 1)
    knowsP = Kn (Agt 1) proposition
    falsehood = Ng Top
    acceptingFutures = ObAlt a (ObCat b (ObStar c))
    branching = twoWorlds choice a
    futureBranching = twoWorlds (ObCat choice c) (ObAlt (ObCat a c) (ObCat b (ObLit "D")))
    cycling = twoWorlds (ObStar a) ObEps
    testProtocol = Po [0] [Agt 1] [(0,PtTest (PrpB (P 1)))] [(Agt 1,[[0]])]
    replacement = Po [0] [Agt 1] [(0,PtLit "B")] [(Agt 1,[[0]])]
    eventProtocol relation = Po [0,1] [Agt 1]
        [(0,PtTest (PrpB (P 1))), (1,PtTest (BNeg (PrpB (P 1))))]
        [(Agt 1,relation)]
    finiteCases = [(PO choice knowsP, False), (PO choice (Ng knowsP), False)
                  , (PO b knowsP, True), (PO ObEps knowsP, False)
                  , (PO ObDel falsehood, True), (PU (testProtocol,0) knowsP, True)]

-- | A valid singleton model, and a two-world model with one uninformed agent.
single :: ObExpr -> MC.EpExpM Int
single expectation = MC.Mo [0] [Agt 1] [(0,[P 1])]
    [(0,expectation)] [(Agt 1,[[0]])]

twoWorlds :: ObExpr -> ObExpr -> MC.EpExpM Int
twoWorlds actual other = MC.Mo [0,1] [Agt 1] [(0,[P 1]),(1,[])]
    [(0,actual),(1,other)] [(Agt 1,[[0,1]])]

accepts :: ObExpr -> String -> Bool
accepts expression = acceptsEvents expression . map (:[])

-- | Whole event names preserve boundaries that character concatenation loses.
acceptsEvents :: ObExpr -> ObservationWord -> Bool
acceptsEvents expression word = Obs.acceptsEmpty nfaBackend machine state
  where (machine,state) = Obs.consume nfaBackend (Obs.compileResidual nfaBackend expression) word

emptyAfter :: ObExpr -> String -> Bool
emptyAfter expression word = Obs.isEmpty nfaBackend machine state
  where (machine,state) = Obs.consume nfaBackend (Obs.compileResidual nfaBackend expression) (map (:[]) word)

-- | Enumerated finite languages provide an independent backend and membership
-- oracle. This deliberately has no NFA graph or integer state representation.
-- Star is outside this oracle's domain; star regressions above have explicit
-- expected answers and also compare bounded words against regex derivatives.
finiteBackend :: Obs.ObservationBackend (Set.Set ObservationWord) (Set.Set ObservationWord)
finiteBackend = Obs.ObservationBackend
    { Obs.compileLanguage = finiteLanguage
    , Obs.initialState = id
    , Obs.advance = \_ wordsLeft symbol -> Set.fromList
          [rest | word <- Set.toList wordsLeft, Just rest <- [stripPrefix [symbol] word]]
    , Obs.acceptsEmpty = \_ wordsLeft -> [] `Set.member` wordsLeft
    , Obs.isEmpty = \_ wordsLeft -> Set.null wordsLeft
    , Obs.alphabet = Set.toAscList . Set.fromList . concat . Set.toList
    }

finiteLanguage :: ObExpr -> Set.Set ObservationWord
finiteLanguage ObDel = Set.empty
finiteLanguage ObEps = Set.singleton []
finiteLanguage (ObLit symbol) = Set.singleton [symbol]
finiteLanguage (ObAlt left right) = finiteLanguage left `Set.union` finiteLanguage right
finiteLanguage (ObCat left right) = Set.fromList
    [prefix ++ suffix | prefix <- Set.toList (finiteLanguage left), suffix <- Set.toList (finiteLanguage right)]
finiteLanguage (ObStar _) = error "finiteLanguage: test oracle only supports star-free expressions"

finiteExpressions :: [ObExpr]
finiteExpressions = atoms ++ [constructor left right
    | constructor <- [ObAlt, ObCat], left <- atoms, right <- atoms]
    ++ [ObCat (ObAlt ObEps (ObLit "A")) (ObAlt (ObLit "B") ObDel)
       , ObAlt (ObCat (ObLit "A") (ObLit "B")) (ObLit "A")]
  where atoms = [ObDel, ObEps, ObLit "A", ObLit "B"]

sampleWords :: [String]
sampleWords = concat [sequence (replicate size "AB") | size <- [0..4]] ++ ["C", "AC", "#"]

evaluatesInput :: MC.EpExpM Int -> String -> Bool -> Bool
evaluatesInput model input expected = case parseEPL input of
    Left _ -> False
    Right parsed -> case resolveEPL Map.empty parsed of
        Left _ -> False
        Right formula -> MC.isTrueAt model 0 formula == expected
