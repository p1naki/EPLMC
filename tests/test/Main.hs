-- | Handwritten regression cases for the EPL input layer and DFA boundary.
-- This is the eplmc-tests entry point; imports use the eplmc-core library.
-- Building the core dependency invokes Alex/Happy through Cabal.
module Main (main) where

import Control.Monad (foldM)
import Data.Either (isLeft)
import qualified Data.Map as Map
import BoolForm (Proposition(..), BForm(..))
import ObExpr
import ObParser (parseObExpr)
import PrtExpr (PrtExpr(..))
import PrtParser (parsePrtExpr)
import Util (Agent(..))
import EPLSyntax
import EPLInput
import EPLFormParser (parseEPL)
import qualified EPLMC as MC
import qualified Ob2DFA as DFA
import ObservationTests (observationChecks)

-- | Report failing case names without writing diagnostic artifacts.
main :: IO ()
main = case [label | (label,passed) <- checks, not passed] of
    [] -> putStrLn (show (length checks) ++ " regression cases passed")
    failures -> ioError (userError (unlines failures))

-- | Independent examples exercise parsing, resolution, and evaluation rather
-- than asserting implementation details such as generated parser states.
checks :: [(String,Bool)]
checks =
    [ ("truth", resolvesTo "true" Top)
    , ("false", resolvesTo "false" (Disj []))
    , ("signed identifiers", resolvesTo "know[-1] -2" (Kn (Agt (-1)) (Prp (P (-2)))))
    , ("boolean precedence", resolvesTo "~1 & 2 | 3"
          (Disj [Conj [Ng (Prp (P 1)), Prp (P 2)], Prp (P 3)]))
    , ("general parentheses", resolvesTo "((1))" (Prp (P 1)))
    , ("knowledge scope", resolvesTo "know[1] 1 & 2"
          (Conj [Kn (Agt 1) (Prp (P 1)), Prp (P 2)]))
    , ("parenthesized knowledge scope", resolvesTo "know[1] (1 | 2)"
          (Kn (Agt 1) (Disj [Prp (P 1), Prp (P 2)])))
    , ("observation precedence", resolvesTo "observe[A+B.C*] 1"
          (PO (ObAlt (ObLit "A") (ObCat (ObLit "B") (ObStar (ObLit "C")))) (Prp (P 1))))
    , ("nested modalities", resolvesTo "observe[(A+B)*] know[2] ~1"
          (PO (ObStar (ObAlt (ObLit "A") (ObLit "B"))) (Kn (Agt 2) (Ng (Prp (P 1))))))
    , ("legacy @ input mapping", resolvesTo "observe[@] true" (PO ObDel Top))
    , ("legacy $ input mapping", resolvesTo "observe[$] true" (PO ObEps Top))
    , ("legacy observation grouped alternative", parseObExpr "(A+B)*"
          == ObStar (ObAlt (ObLit "A") (ObLit "B")))
    , ("legacy observation grouped concatenation", parseObExpr "(A.B)*"
          == ObStar (ObCat (ObLit "A") (ObLit "B")))
    , ("legacy observation operator precedence", parseObExpr "(A+B.C*)"
          == ObAlt (ObLit "A") (ObCat (ObLit "B") (ObStar (ObLit "C"))))
    , ("legacy observation left associativity", parseObExpr "(A+B+C)"
          == ObAlt (ObAlt (ObLit "A") (ObLit "B")) (ObLit "C"))
    , ("legacy observation symbols", parseObExpr "@" == ObDel && parseObExpr "$" == ObEps)
    , ("legacy protocol grouped alternative", parsePrtExpr "(A+B)*"
          == PtStar (PtAlt (PtLit "A") (PtLit "B")))
    , ("legacy protocol grouped concatenation", parsePrtExpr "(A.B)*"
          == PtStar (PtCat (PtLit "A") (PtLit "B")))
    , ("legacy protocol operator precedence", parsePrtExpr "(A+B.C*)"
          == PtAlt (PtLit "A") (PtCat (PtLit "B") (PtStar (PtLit "C"))))
    , ("legacy protocol left associativity", parsePrtExpr "(A.B.C)"
          == PtCat (PtCat (PtLit "A") (PtLit "B")) (PtLit "C"))
    -- A newline ends the legacy Boolean-test token before the protocol ')'.
    , ("legacy protocol grouped test", parsePrtExpr "(?1\n)" == PtTest (PrpB (P 1)))
    , ("legacy protocol grouped test under star", parsePrtExpr "(?1\n)*"
          == PtStar (PtTest (PrpB (P 1))))
    , ("legacy protocol symbols", parsePrtExpr "@" == PtDel && parsePrtExpr "$" == PtEps)
    , ("named update", resolvesTo "update[announcement,0] 1"
          (PU (protocol,0) (Prp (P 1))))
    , ("single-letter protocol name", resolvesTo "update[p,1] true" (PU (protocol,1) Top))
    , ("keyword prefix in name", resolvesTo "update[know_more,0] true" (PU (protocol,0) Top))
    , ("whitespace", resolvesTo "\n know [ 1 ]\t( 1 ) " (Kn (Agt 1) (Prp (P 1))))
    , ("empty input rejected", isLeft (parseEPL ""))
    , ("trailing input rejected", isLeft (parseEPL "true false"))
    , ("missing event rejected", isLeft (parseEPL "update[announcement,] 1"))
    , ("named proposition", resolvesTo "door_open" (Prp (NamedProp "door_open")))
    , ("named Boolean test", parsePrtExpr "?door_open.Bell"
          == PtCat (PtTest (PrpB (NamedProp "door_open"))) (PtLit "Bell"))
    , ("standalone named event", parseObExpr "Bell.DoorOpened2"
          == ObCat (ObLit "Bell") (ObLit "DoorOpened2"))
    , ("long event is one literal", resolvesTo "observe[DoorOpened2] door_open"
          (PO (ObLit "DoorOpened2") (Prp (NamedProp "door_open"))))
    , ("lowercase event rejected", isLeft (parseEPL "observe[bell] true"))
    , ("uppercase proposition rejected", isLeft (parseEPL "Door_open"))
    , ("event starting with a digit rejected", isLeft (parseEPL "observe[2Bell] true"))
    , ("reserved marker rejected", isLeft (parseEPL "observe[#] true"))
    , ("integer overflow rejected", isLeft (parseEPL (replicate 100 '9')))
    , ("unexpected token position", errorAt "1\n & )" 2 4 ")")
    , ("EOF position", errorAt "know[1]" 1 8 "")
    , ("lexical error position", errorAt "true\n#" 2 1 "#")
    , ("unknown model", resolutionFails unknownModel "update[missing,0] true")
    , ("unknown event", resolutionFails unknownEvent "update[announcement,9] true")
    , ("missing event expression", resolutionFails missingExpression "update[incomplete,0] true")
    , ("no accepting word", DFA.findWitness (observationDfa ObDel) == Right Nothing)
    , ("empty accepting word", DFA.findWitness (observationDfa ObEps) == Right (Just []))
    , ("nonempty accepting word", DFA.findWitness (observationDfa (ObLit "A")) == Right (Just ["A"]))
    , ("named-event DFA witness", DFA.findWitness
          (observationDfa (ObCat (ObLit "Bell") (ObLit "DoorOpened")))
          == Right (Just ["Bell", "DoorOpened"]))
    , ("missing start reported", DFA.findWitness (DFA.ObD [9] [[0]] [] [] [])
          == Left (DFA.MissingStartState [9]))
    , ("missing edge endpoint reported", DFA.findWitness
          (DFA.ObD [0] [[0]] [([0],"A",[1])] [] ["A"])
          == Left (DFA.MissingTransitionState [1]))
    , ("unknown symbol reported", DFA.findWitness
          (DFA.ObD [0] [[0]] [([0],"A",[0])] [] [])
          == Left (DFA.UnknownTransitionSymbol "A"))
    , ("conflicting transitions reported", DFA.findWitness
          (DFA.ObD [0] [[0],[1],[2]] [([0],"A",[1]),([0],"A",[2])] [[1]] ["A"])
          == Left (DFA.ConflictingTransition [0] "A"))
    , ("broken path reported", DFA.pathWitness [0] [[1]] []
          == Left (DFA.MissingPathEdge [0] [1]))
    , ("missing product mapping reported", case DFA.convertDFAChecked
          (DFA.PdD ([0],[0]) [] [] [] []) of
              Left (DFA.MissingProductState ([0],[0])) -> True
              _ -> False)
    , ("product retains both matching labels", case DFA.convertProductChecked choice choice of
          Right dfa -> acceptsDfa dfa "A" && acceptsDfa dfa "B"
          Left _ -> False)
    , ("empty language under alternative", acceptsObservation (ObAlt ObDel (ObLit "A")) "A"
          && not (acceptsObservation (ObAlt ObDel (ObLit "A")) "a"))
    , ("empty language on left of concatenation", rejectsSamples (ObCat ObDel (ObLit "A")))
    , ("empty language on right of concatenation", rejectsSamples (ObCat (ObLit "A") ObDel))
    , ("star of empty language", acceptsObservation (ObStar ObDel) ""
          && not (acceptsObservation (ObStar ObDel) "A"))
    , ("nested empty-language concatenation under star",
          acceptsObservation (ObStar (ObCat (ObLit "A") ObDel)) ""
          && not (acceptsObservation (ObStar (ObCat (ObLit "A") ObDel)) "A"))
    , ("epsilon derivative is identity", all (\e -> obQ e ObEps == e)
          [ObDel, ObEps, ObLit "A", ObAlt ObDel (ObLit "A"), ObStar (ObLit "A")])
    , ("empty model update is identity", MC.updPO model [] == model)
    , ("epsilon observation checks its formula", not (MC.isTrueAt model 1 (PO ObEps (Ng Top))))
    , ("empty language has no observation witness",
          MC.publicObservationWitnesses (observationDfa ObDel) (observationDfa (ObLit "A")) == Right [])
    , ("empty-language observation is vacuous", MC.isTrueAt model 1 (PO ObDel (Ng Top)))
    , ("reversed edges fuse", MC.tupleListToErel
          [((2,0),(1,0)),((1,0),(3,0))] stateMap == [[1,2,3]])
    , ("repeated self-loops form one singleton", MC.tupleListToErel
          [((1,0),(1,0)),((1,0),(1,0))] stateMap == [[1]])
    ] ++ observationChecks
  where
    choice = observationDfa (ObAlt (ObLit "A") (ObLit "B"))
    stateMap = Map.fromList [((1,0),1),((2,0),2),((3,0),3)] :: Map.Map (Int,Int) Int
    unknownModel (UnknownProtocol name) = locatedValue name == "missing"
    unknownModel _ = False
    unknownEvent (UnknownEvent _ event) = locatedValue event == 9
    unknownEvent _ = False
    missingExpression (MissingEventProtocol _ event) = locatedValue event == 0
    missingExpression _ = False

protocol :: PrtM Int
protocol = Po [0,1] [Agt 1] [(0,PtEps),(1,PtLit "A")] [(Agt 1,[[0,1]])]

environment :: ProtocolEnv
environment = Map.fromList
    [ ("announcement",protocol), ("p",protocol), ("know_more",protocol)
    , ("incomplete",Po [0] [] [] [])
    ]

model :: MC.EpExpM Int
model = MC.Mo [1] [Agt 1] [(1,[])] [(1,ObLit "A")] [(Agt 1,[[1]])]

resolvesTo :: String -> EPLForm Int -> Bool
resolvesTo input expected = case parseEPL input of
    Left _ -> False
    Right parsed -> resolveEPL environment parsed == Right expected

resolutionFails :: (ResolveError -> Bool) -> String -> Bool
resolutionFails predicate input = case parseEPL input of
    Left _ -> False
    Right parsed -> case resolveEPL environment parsed of
        Left failure -> predicate failure
        Right _ -> False

errorAt :: String -> Int -> Int -> String -> Bool
errorAt input line column spelling = case parseEPL input of
    Left failure -> sourceLine (errorPosition failure) == line
                 && sourceColumn (errorPosition failure) == column
                 && errorToken failure == spelling
    Right _ -> False

observationDfa :: ObExpr -> DFA.ObDFA
observationDfa = DFA.eliminateDeads . DFA.filterMark . DFA.buildDfa

acceptsObservation :: ObExpr -> String -> Bool
acceptsObservation expression = acceptsDfa (observationDfa expression)

-- | Direct transition-table simulation gives the witness tests a separate
-- acceptance check, without using the search or expression-derivative code.
acceptsDfa :: DFA.ObDFA -> String -> Bool
acceptsDfa (DFA.ObD start _ transitions finals _) word =
    maybe False (`elem` finals) (foldM step start (map (:[]) word))
  where
    table = [((source,symbol),target) | (source,symbol,target) <- transitions]
    step state symbol = lookup (state,symbol) table

rejectsSamples :: ObExpr -> Bool
rejectsSamples expression = all (not . acceptsObservation expression) ["","A","AA","B"]
