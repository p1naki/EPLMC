-- | Regular expressions describing possible observation strings, together
-- with simplification and operations for consuming an observation prefix.
module ObExpr where

import Data.Set as S

-- | One atomic observation label, independent of any proposition name.
-- Text input uses uppercase-leading names; the core treats labels as opaque.
type Event = String

-- | A concrete observation is a sequence of events, not a string of letters.
type ObservationWord = [Event]

-- | Observation syntax. ObDel denotes the empty language; ObEps denotes
-- the language containing only the empty word. The remaining constructors
-- represent one named event, choice, concatenation, and zero or more repeats.
data ObExpr = ObDel
            | ObEps
            | ObLit Event
            | ObAlt ObExpr ObExpr
            | ObCat ObExpr ObExpr
            | ObStar ObExpr
  deriving (Eq,Ord)

-- | Display expressions using $ for the empty language and @ for epsilon.
-- ObParser uses the opposite token-to-constructor mapping for these symbols.
-- Preserve that existing convention; displaying and parsing an expression
-- therefore need not recover the same constructor.
showObExpr :: ObExpr -> String
showObExpr ObDel         = "$"
showObExpr ObEps         = "@"
showObExpr (ObLit name)  = name
showObExpr (ObAlt e1 e2) = "(" ++ showObExpr e1 ++  "+" ++ showObExpr e2 ++ ")"
showObExpr (ObCat e1 e2) = "(" ++ showObExpr e1 ++ "." ++ showObExpr e2 ++ ")"
showObExpr (ObStar e)   = showObExpr e ++ "*"

instance Show ObExpr where
    show = showObExpr

-- | Apply local regular-expression identities, simplifying children in the
-- general cases. This is one pass, not a canonical normal form: a parent
-- made reducible by a child rewrite is not necessarily simplified again.
obRedux :: ObExpr -> ObExpr
obRedux ObDel           = ObDel
obRedux ObEps           = ObEps
obRedux (ObLit e)       = ObLit e
obRedux (ObAlt e ObDel) = e
obRedux (ObAlt ObDel e) = e
obRedux (ObCat _ ObDel) = ObDel
obRedux (ObCat ObDel _) = ObDel
obRedux (ObCat e ObEps) = e
obRedux (ObCat ObEps e) = e
obRedux (ObStar ObDel)  = ObEps
obRedux (ObStar ObEps)  = ObEps
obRedux (ObAlt e1 e2)   = if (e1 == e2) then e1 else  ObAlt (obRedux e1) (obRedux e2)
obRedux (ObCat e1 e2)   = ObCat (obRedux e1) (obRedux e2)
obRedux (ObStar e)      = ObStar (obRedux e)

-- | Append the end marker used by the DFA construction. Callers must reserve
-- '#' for this purpose rather than use it as an ordinary observation symbol.
obAugment :: ObExpr -> ObExpr
obAugment e = ObCat e (ObLit "#")

-- | Extract the epsilon part of an expression: ObEps when it accepts the
-- empty word, and ObDel otherwise. Used in the concatenation derivative.
obAux :: ObExpr -> ObExpr
obAux ObDel         = ObDel
obAux ObEps         = ObEps
obAux (ObLit _)     = ObDel
obAux (ObAlt e1 e2) = obRedux(ObAlt (obRedux(obAux e1)) (obRedux(obAux e2)))
obAux (ObCat e1 e2) = obRedux(ObCat (obRedux(obAux e1)) (obRedux(obAux e2)))
obAux (ObStar _)    = ObEps

-- | Test whether the expression permits an empty observation.
obNullable :: ObExpr -> Bool
obNullable r = if obRedux(obAux r) == ObDel then False else True

-- | Decide language emptiness structurally, independently of simplification.
-- For this grammar, a concatenation is empty iff either operand is empty;
-- a choice is empty iff both operands are empty. A star always contains
-- epsilon. This remains exact even when obRedux leaves nested empty terms.
obEmpty :: ObExpr -> Bool
obEmpty ObDel = True
obEmpty ObEps = False
obEmpty (ObLit _) = False
obEmpty (ObAlt left right) = obEmpty left && obEmpty right
obEmpty (ObCat left right) = obEmpty left || obEmpty right
obEmpty (ObStar _) = False

-- | Compute a residual expression after consuming an observation prefix.
-- The second argument is intended to be ObEps, a literal, or a concatenation
-- of literals, as produced by makeObs. Consuming ObEps returns the original
-- expression unchanged, including ObDel. Concatenations are consumed left
-- to right; choice and repetition in that argument do not implement a
-- general language quotient.
obQ :: ObExpr -> ObExpr -> ObExpr
obQ e ObEps = e
obQ e (ObCat l1 l2) = obRedux( obQ (obRedux (obQ e l1) ) l2)
obQ (ObDel) _     = ObDel
obQ (ObEps) l   = if (ObEps == obRedux(l)) then ObEps else ObDel
obQ (ObLit e) l = if (ObLit e /= l) then ObDel else ObEps
obQ (ObStar e) l    =  obRedux(ObCat (obRedux (obQ e l)) (obRedux (ObStar e)))
obQ (ObCat e1 e2) l = obRedux(ObAlt (obRedux(ObCat (obRedux(obQ e1 l)) e2))
                             (obRedux(ObCat (obAux e1) (obRedux(obQ e2 l)))))
obQ (ObAlt e1 e2) l =  obRedux(ObAlt (obRedux(obQ e1 l)) (obRedux(obQ e2 l)))

-- | Encode a sequence such as ["Bell", "DoorOpened"] as a concatenation.
-- An empty list is represented by ObEps; "Bell" remains one atomic event.
makeObs :: ObservationWord -> ObExpr
makeObs [] = ObEps
makeObs (x:xs) = obRedux(ObCat (ObLit x) (makeObs xs))

-- | Collect all event labels, removing duplicates. Encountering ObDel
-- anywhere in the expression raises an error; ObEps contributes no symbols.
findCharSet :: ObExpr -> Set Event
findCharSet ObDel = error "Empty Language"
findCharSet ObEps = S.fromList []
findCharSet (ObLit a) = S.fromList[a]
findCharSet (ObCat a b) = S.union (findCharSet a)  (findCharSet b)
findCharSet (ObAlt a b) = S.union (findCharSet a)  (findCharSet b)
findCharSet (ObStar a) = findCharSet a

