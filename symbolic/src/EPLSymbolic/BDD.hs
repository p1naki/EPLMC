-- | BDD operations used by the symbolic evaluator. World and event bits use
-- even variable numbers, with odd copies for alternative worlds. Observation
-- bits use separate even numbers and stay fixed during knowledge checks.
module EPLSymbolic.BDD
    ( Diagram, false, true, conjunction, disjunction, intersection, difference
    , variable, substitute, exists, prime
    , cube, currentVariables, bitWidth, evaluateCode, nodeCount
    ) where

import Data.Bits (testBit)
import qualified Data.IntMap.Strict as IntMap
import qualified Data.IntSet as IntSet
import qualified Data.List as List
import qualified Data.DecisionDiagram.BDD as BDD

type Diagram = BDD.BDD BDD.AscOrder

false, true :: Diagram
false = BDD.false
true = BDD.true

conjunction, disjunction :: [Diagram] -> Diagram
conjunction = List.foldl' intersection true
disjunction = List.foldl' (BDD..||.) false

intersection, difference :: Diagram -> Diagram -> Diagram
intersection = (BDD..&&.)
difference left right = left BDD..&&. BDD.notB right

variable :: Int -> Diagram
variable = BDD.var

-- | Replace variables with Boolean conditions simultaneously. A replacement
-- is read as supplied; other replacements are not applied inside it.
-- The fold visits each shared node once. Rebuilding with if-then-else keeps
-- the BDD ordered even when replacements refer to earlier variables.
substitute :: [(Int, Diagram)] -> Diagram -> Diagram
substitute replacements = BDD.fold' branch leaf
  where
    table = IntMap.fromList replacements
    branch index low high = BDD.ite (IntMap.findWithDefault (BDD.var index) index table) high low
    leaf value = if value then true else false

-- | Existentially eliminate the given variables, leaving all others intact.
exists :: [Int] -> Diagram -> Diagram
exists = BDD.existsSet . IntSet.fromList

-- | Replace the listed world variables with their alternative-world copies.
-- Other variables, including those describing observation history, stay fixed.
prime :: [Int] -> Diagram -> Diagram
prime variables = substitute [(v, BDD.var (v + 1)) | v <- variables]

-- | Encode a nonnegative identifier in the supplied least-significant-first
-- bit vector. Callers must ensure the identifier fits. Zero bits encode the
-- sole element of a singleton domain; unused encodings are excluded by its BDD.
cube :: [Int] -> Int -> Diagram
cube variables code = conjunction
    [ if testBit code bit then BDD.var index else BDD.notB (BDD.var index)
    | (bit, index) <- zip [0..] variables ]

currentVariables :: Int -> [Int]
currentVariables width = [2 * bit | bit <- [0 .. width - 1]]

-- | Number of bits needed for codes 0 through count-1; singleton and empty
-- domains need no bits. Empty domains still have the diagram false.
bitWidth :: Int -> Int
bitWidth count = length (takeWhile (> 0) (iterate (`div` 2) (count - 1)))

-- | Query a diagram over current-world bits using its dense original-world
-- code. Used only after internal protocol event bits have been eliminated.
evaluateCode :: Int -> Diagram -> Bool
evaluateCode code = BDD.evaluate (\index -> testBit code (index `div` 2))

nodeCount :: Diagram -> Int
nodeCount = BDD.numNodes
