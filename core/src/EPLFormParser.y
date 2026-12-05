{
-- | Maintained Happy source for EPL formulas. Parsing produces an unresolved
-- formula; EPLInput.resolveEPL supplies named protocol models separately.
module EPLFormParser (parseEPL) where

import BoolForm (Proposition(..))
import ObExpr (ObExpr(..))
import Util (Agent(..))
import EPLInput
import POLToken (scanPOLTokens)
}

%name parseEPLTokens Input
%tokentype { EPLToken }
%monad { ParseResult } { (>>=) } { return }
%error { unexpectedToken }
%expect 0

%token
    integer { IntegerToken $$ }
    name    { NameToken $$ }
    true    { SymbolToken (Located _ _ Truth) }
    false   { SymbolToken (Located _ _ Falsity) }
    know    { SymbolToken (Located _ _ Know) }
    observe { SymbolToken (Located _ _ Observe) }
    update  { SymbolToken (Located _ _ Update) }
    '&'     { SymbolToken (Located _ _ And) }
    '|'     { SymbolToken (Located _ _ Or) }
    '~'     { SymbolToken (Located _ _ Negate) }
    '('     { SymbolToken (Located _ _ LParen) }
    ')'     { SymbolToken (Located _ _ RParen) }
    '['     { SymbolToken (Located _ _ LBracket) }
    ']'     { SymbolToken (Located _ _ RBracket) }
    ','     { SymbolToken (Located _ _ Comma) }
    '+'     { SymbolToken (Located _ _ Plus) }
    '.'     { SymbolToken (Located _ _ Dot) }
    '*'     { SymbolToken (Located _ _ Star) }
    '@'     { SymbolToken (Located _ _ At) }
    '$'     { SymbolToken (Located _ _ Dollar) }
    eof     { SymbolToken (Located _ _ EndInput) }

%%

-- Explicit EOF ensures full consumption and gives incomplete formulas a
-- location. Precedence is encoded by the grammar: unary operators bind
-- tighter than conjunction, which binds tighter than disjunction.
Input :: { ParsedFormula }
    : Formula eof                       { $1 }

Formula :: { ParsedFormula }
    : Formula '|' Conjunction           { ParsedDisj [$1,$3] }
    | Conjunction                       { $1 }

Conjunction :: { ParsedFormula }
    : Conjunction '&' Unary              { ParsedConj [$1,$3] }
    | Unary                             { $1 }

Unary :: { ParsedFormula }
    : '~' Unary                         { ParsedNg $2 }
    | know '[' integer ']' Unary        { ParsedKn (Agt (locatedValue $3)) $5 }
    | observe '[' Observation ']' Unary { ParsedPO $3 $5 }
    | update '[' name ',' integer ']' Unary
                                        { ParsedPU (ProtocolRef $3 $5) $7 }
    | Atom                              { $1 }

Atom :: { ParsedFormula }
    : true                              { ParsedTop }
    | false                             { ParsedDisj [] }
    | integer                           { ParsedPrp (P (locatedValue $1)) }
    | name                              {% fmap ParsedPrp (propositionLiteral $1) }
    | '(' Formula ')'                   { $2 }

-- Observation syntax is parsed in place, with no substring parsing in lexer
-- actions. Its precedence remains star, concatenation, then alternative.
Observation :: { ObExpr }
    : Observation '+' Sequence          { ObAlt $1 $3 }
    | Sequence                          { $1 }

Sequence :: { ObExpr }
    : Sequence '.' Repetition           { ObCat $1 $3 }
    | Repetition                        { $1 }

Repetition :: { ObExpr }
    : Repetition '*'                    { ObStar $1 }
    | ObservationAtom                   { $1 }

-- Preserve the existing end-to-end ObToken.x/ObParser.y convention:
-- the INPUT character @ yields ObDel and $ yields ObEps. This differs from
-- showObExpr; adding named events does not change this token mapping.
ObservationAtom :: { ObExpr }
    : name                              {% observationLiteral $1 }
    | '@'                               { ObDel }
    | '$'                               { ObEps }
    | '(' Observation ')'               { $2 }

{

-- | Parse one complete formula. Lexical, numeric, and grammatical errors
-- carry source locations. Protocol lookup is deferred to resolveEPL.
-- Example: know[1] (door_open | observe[Bell.DoorOpened*] ~2)
parseEPL :: String -> ParseResult ParsedFormula
parseEPL input = scanPOLTokens input >>= parseEPLTokens
}
