-- | Protocol expressions extend observation expressions with Boolean tests.
-- Tests are resolved against a world's valuation before observation updates.
module PrtExpr where

import BoolForm
import ObExpr (ObExpr(..), Event, obRedux)

-- | Protocol syntax: empty language, empty word, literal, choice, test,
-- concatenation, and repetition. A successful test consumes no event;
-- a failed test allows no execution.
data PrtExpr = PtDel
            | PtEps
            | PtLit Event
            | PtAlt PrtExpr PrtExpr
            | PtTest BForm
            | PtCat PrtExpr PrtExpr
            | PtStar PrtExpr
  deriving (Eq)

-- | Display a protocol using regular-expression operators and ? for tests.
-- Boolean propositions display a P prefix, and PrtParser uses the opposite
-- token-to-constructor mapping for @ and $. Preserve those conventions;
-- the display format is not a guaranteed parser round trip.
showPtExpr :: PrtExpr -> String
showPtExpr PtDel         = "$"
showPtExpr PtEps         = "@"
showPtExpr (PtLit name)  = name
showPtExpr (PtTest f)    = "?" ++ show f
showPtExpr (PtAlt e1 e2) = "(" ++ showPtExpr e1 ++  "+" ++ showPtExpr e2 ++ ")"
showPtExpr (PtCat e1 e2) = "(" ++ showPtExpr e1 ++ "." ++ showPtExpr e2 ++ ")"
showPtExpr (PtStar e)    = showPtExpr e ++ "*"

instance Show PrtExpr where
    show = showPtExpr

-- | Resolve every test using the same valuation and produce an observation
-- expression. True tests become ObEps and false tests become ObDel; composite
-- expressions receive the local simplifications provided by obRedux.
-- For example, ptConvert (PtTest (PrpB (P 1))) [P 1] is ObEps.
ptConvert :: PrtExpr -> [Proposition] -> ObExpr
ptConvert PtDel _          = ObDel
ptConvert PtEps _          = ObEps
ptConvert (PtLit c) _      = ObLit c
ptConvert (PtTest f) ps     = if (isValid ps f) then ObEps else ObDel
ptConvert (PtAlt e1 e2) ps  = obRedux ( ObAlt (ptConvert e1 ps) (ptConvert e2 ps))
ptConvert (PtCat e1 e2) ps  = obRedux ( ObCat (ptConvert e1 ps) (ptConvert e2 ps))
ptConvert (PtStar e) ps     = obRedux (ObStar (ptConvert e ps))
