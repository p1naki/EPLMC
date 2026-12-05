-- | Propositions and Boolean formulas used as tests in protocol expressions.
-- A valuation lists the propositions that are true; all others are false.
module BoolForm where

-- In BFormParser: parseBForm "(1|2)" = BOr (PrpB (P 1)) (PrpB (P 2)).

-- | A fact identified by a legacy integer or a case-sensitive name. Names and
-- observation labels are separate types and have no implicit logical relation.
data Proposition = P Int | NamedProp String
    deriving (Eq,Ord)

instance Show Proposition where
    show (P n) = "P" ++ show n
    show (NamedProp name) = name

-- | Syntax for an atomic proposition, negation, conjunction, or disjunction.
data BForm = PrpB Proposition
           | BNeg BForm
           | BAnd BForm BForm
           | BOr BForm BForm
  deriving (Eq)

-- | Display a formula, parenthesising binary operations to retain grouping.
-- Named facts display as their names. Numbered facts retain the old P prefix,
-- although BoolToken expects bare integers, so display is not a parser round trip.
showBForm :: BForm -> String
showBForm (PrpB p)    = show p
showBForm (BNeg e)     = "~" ++ showBForm e
showBForm (BAnd e1 e2) = "(" ++ showBForm e1 ++  "&" ++ showBForm e2 ++ ")"
showBForm (BOr e1 e2)  = "(" ++ showBForm e1 ++ "|" ++ showBForm e2 ++ ")"

instance Show BForm where
    show = showBForm

-- | Evaluate a formula under one valuation. Despite the name, this does not
-- test validity under every possible valuation. Duplicate propositions in
-- the valuation have no effect.
isValid :: [Proposition] -> BForm -> Bool
isValid ps (PrpB p)     = p `elem` ps
isValid ps (BNeg f)     = not (isValid ps f)
isValid ps (BOr f1 f2)  = (isValid ps f1) || (isValid ps f2)
isValid ps (BAnd f1 f2) = (isValid ps f1) && (isValid ps f2)
