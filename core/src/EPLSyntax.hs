-- | Shared EPL formula and protocol-model types. This handwritten module
-- depends on expression types and utilities, but not on parsing or evaluation.
module EPLSyntax (EPLForm(..), PrtM(..), PtdPrtM) where

import BoolForm (Proposition)
import ObExpr (ObExpr)
import PrtExpr (PrtExpr)
import Util (Agent, Erel)

-- | Formula syntax: truth, propositions, negation, finite conjunction and
-- disjunction, knowledge, public observation, and a pointed protocol update.
-- The parameter phi is carried recursively but stores no value of its own.
data EPLForm phi = Top
            | Prp Proposition
            | Ng (EPLForm phi)
            | Conj [EPLForm phi]
            | Disj [EPLForm phi]
            | Kn Agent (EPLForm phi)
            | PO ObExpr (EPLForm phi)
            | PU PtdPrtM (EPLForm phi)
          deriving (Eq,Show)

-- | Protocol model: event identifiers, agents, a protocol expression for
-- each event, and each agent's equivalence classes of events. Event lookups
-- and agent lookups must be defined wherever the model is used.
data PrtM state = Po
    [state]
    [Agent]
    [(state,PrtExpr)]
    [(Agent,Erel state)]
    deriving (Eq)

-- | A protocol model together with its designated event identifier.
type PtdPrtM = (PrtM Int, Int)

instance Show state => Show (PrtM state) where
  show (Po objects ags prt accs) = concat
    [ "Po\n  "
    , show objects, "\n  "
    , show ags, "\n  "
    , show prt, "\n  "
    , show accs, "\n  "
    ]
