-- | Handwritten support for EPL input: located tokens, unresolved formulas,
-- structured errors, and pure resolution of named protocol models.
module EPLInput
    ( SourcePos(..), Located(..), ParseError(..), ParseResult
    , EPLSymbol(..), EPLToken(..), tokenPosition, tokenSpelling
    , integerToken, propositionLiteral, observationLiteral, unexpectedToken
    , ParsedFormula(..), ProtocolRef(..), ProtocolEnv, ResolveError(..)
    , resolveEPL
    ) where

import qualified Data.Map as Map
import Text.Read (readMaybe)
import BoolForm (Proposition(..))
import EPLNames (isPropositionName, isEventName)
import ObExpr (ObExpr(..))
import EPLSyntax (EPLForm(..), PrtM(..), PtdPrtM)
import Util (Agent)

-- | Zero-based character offset and one-based line/column. The lexer uses
-- Alex's position tracking, including its eight-column tab stops.
data SourcePos = SourcePos
    { sourceOffset :: Int
    , sourceLine :: Int
    , sourceColumn :: Int
    } deriving (Eq,Ord,Show)

-- | A value with its starting position and original source spelling.
data Located a = Located
    { locatedAt :: SourcePos
    , locatedText :: String
    , locatedValue :: a
    } deriving (Eq,Show)

-- | A lexical or grammatical failure. EOF uses an empty errorToken.
data ParseError = ParseError
    { errorPosition :: SourcePos
    , errorToken :: String
    , errorMessage :: String
    } deriving (Eq,Show)

type ParseResult a = Either ParseError a

-- | Fixed keywords and punctuation. At and Dollar represent the characters
-- themselves; the observation grammar assigns their existing meanings.
data EPLSymbol = Truth | Falsity | Know | Observe | Update
               | And | Or | Negate | LParen | RParen
               | LBracket | RBracket | Comma | Plus | Dot | Star | At | Dollar
               | EndInput
    deriving (Eq,Show)

-- | All lexer rules produce this single token type. Names and integers
-- retain locations for semantic errors such as unknown protocol references.
data EPLToken = IntegerToken (Located Int)
              | NameToken (Located String)
              | SymbolToken (Located EPLSymbol)
    deriving (Eq,Show)

-- | Starting position of any token, including the explicit EOF token.
tokenPosition :: EPLToken -> SourcePos
tokenPosition (IntegerToken x) = locatedAt x
tokenPosition (NameToken x) = locatedAt x
tokenPosition (SymbolToken x) = locatedAt x

-- | Original token text; EOF has the empty spelling.
tokenSpelling :: EPLToken -> String
tokenSpelling (IntegerToken x) = locatedText x
tokenSpelling (NameToken x) = locatedText x
tokenSpelling (SymbolToken x) = locatedText x

-- | Convert a decimal token without exceptions or Int overflow. Bounds are
-- checked as Integer before conversion to the identifiers used by the model.
integerToken :: SourcePos -> String -> ParseResult EPLToken
integerToken pos spelling = case readMaybe spelling :: Maybe Integer of
    Just n | n >= toInteger (minBound :: Int)
           , n <= toInteger (maxBound :: Int) ->
        Right (IntegerToken (Located pos spelling (fromInteger n)))
    _ -> Left (ParseError pos spelling "Expected a decimal integer within Int bounds")

-- | Name a fact without changing the meanings of the reserved EPL keywords.
propositionLiteral :: Located String -> ParseResult Proposition
propositionLiteral name
    | isPropositionName (locatedValue name) = Right (NamedProp (locatedValue name))
    | otherwise = Left (ParseError (locatedAt name) (locatedText name)
        "A proposition name must start lowercase; use letters, digits, or underscores")

-- | Match one uppercase-leading event name, not a sequence of its letters.
-- Context distinguishes event names from protocol-model names.
observationLiteral :: Located String -> ParseResult ObExpr
observationLiteral name
    | isEventName (locatedValue name) = Right (ObLit (locatedValue name))
    | otherwise = Left (ParseError (locatedAt name) (locatedText name)
        "An event name must start uppercase; use letters, digits, or underscores")

-- | Report the offending lookahead token. The lexer appends an explicit EOF
-- token, so normal end-of-input errors retain their actual source position.
unexpectedToken :: [EPLToken] -> ParseResult a
unexpectedToken (token:_) = Left (ParseError (tokenPosition token)
    (tokenSpelling token) "Unexpected token or incomplete EPL formula")
unexpectedToken [] = Left (ParseError (SourcePos 0 1 1) ""
    "Missing end-of-input token")

-- | Formula syntax before protocol names have been resolved. Parsing builds
-- this tree without looking up models or evaluating formulas. False is an
-- empty ParsedDisj, matching the evaluator's empty-disjunction convention.
data ParsedFormula = ParsedTop
                   | ParsedPrp Proposition
                   | ParsedNg ParsedFormula
                   | ParsedConj [ParsedFormula]
                   | ParsedDisj [ParsedFormula]
                   | ParsedKn Agent ParsedFormula
                   | ParsedPO ObExpr ParsedFormula
                   | ParsedPU ProtocolRef ParsedFormula
    deriving (Eq,Show)

-- | A protocol model name and event identifier, each with its own location.
data ProtocolRef = ProtocolRef
    { referencedProtocol :: Located String
    , referencedEvent :: Located Int
    } deriving (Eq,Show)

-- | Caller-supplied protocol models, keyed by case-sensitive names.
type ProtocolEnv = Map.Map String (PrtM Int)

-- | Resolution failures retain the exact name or event token. Resolution
-- checks the designated event and its expression; callers remain responsible
-- for the rest of each model's valuation/accessibility invariants.
data ResolveError = UnknownProtocol (Located String)
                  | UnknownEvent (Located String) (Located Int)
                  | MissingEventProtocol (Located String) (Located Int)
    deriving (Eq,Show)

-- | Resolve named updates into the existing evaluator AST. Formula order
-- and expression syntax are retained; no simplification or evaluation occurs.
resolveEPL :: ProtocolEnv -> ParsedFormula -> Either ResolveError (EPLForm Int)
resolveEPL _ ParsedTop = Right Top
resolveEPL _ (ParsedPrp p) = Right (Prp p)
resolveEPL env (ParsedNg f) = Ng <$> resolveEPL env f
resolveEPL env (ParsedConj fs) = Conj <$> mapM (resolveEPL env) fs
resolveEPL env (ParsedDisj fs) = Disj <$> mapM (resolveEPL env) fs
resolveEPL env (ParsedKn agent f) = Kn agent <$> resolveEPL env f
resolveEPL env (ParsedPO expression f) = PO expression <$> resolveEPL env f
resolveEPL env (ParsedPU reference f) = do
    pointed <- resolveProtocol env reference
    body <- resolveEPL env f
    Right (PU pointed body)

-- | Resolve the model before checking its designated event. The environment
-- is immutable and is shared by every update in the parsed formula.
resolveProtocol :: ProtocolEnv -> ProtocolRef -> Either ResolveError PtdPrtM
resolveProtocol env (ProtocolRef name event) =
    case Map.lookup (locatedValue name) env of
        Nothing -> Left (UnknownProtocol name)
        Just model@(Po events _ protocols _)
            | locatedValue event `notElem` events -> Left (UnknownEvent name event)
            | otherwise -> case lookup (locatedValue event) protocols of
                Nothing -> Left (MissingEventProtocol name event)
                Just _ -> Right (model, locatedValue event)
