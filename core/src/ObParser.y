{
-- | Legacy observation parser. Operator precedence and the lexer/parser
-- @/$ mapping are preserved, including the restricted parenthesized forms.
-- A literal is one uppercase-leading event name, such as Bell or DoorOpened2.
module ObParser where

import ObToken
import ObExpr
}

%name obexpr
%tokentype { ObToken }
%error { parseObErr }
%expect 0

%token
    ATOM  { ObTokenSym $$ }
    '+'   { ObTokenAlt }
    '.'   { ObTokenCat }
    '*'   { ObTokenStar }
    '@'   { ObTokenDel }
    '$'   { ObTokenEps }
    '('   { ObTokenLParen }
    ')'   { ObTokenRParen }

%left '+'
%left '.'
%right '*'
-- Complete an explicit parenthesized alternative/concatenation before
-- reducing its unparenthesized counterpart. This makes the previous default
-- shift on ')' explicit, including when a trailing star follows the group.
%nonassoc ')'
%%

ObExpr : '(' ObExpr '+' ObExpr ')'    { ObAlt $2 $4 }
       | ObExpr '+' ObExpr            { ObAlt $1 $3 }
       | '(' ObExpr '.' ObExpr ')'    { ObCat $2 $4 }
       | ObExpr '.' ObExpr            { ObCat $1 $3 }
       | '(' ObExpr ')' '*'           { ObStar $2 }
       | ObExpr '*'                   { ObStar $1}
       | ATOM                         { ObLit $1 }
       | '$'                          { ObDel }
       | '@'                          { ObEps }

{
parseObErr :: [ObToken] -> a
parseObErr _ = error "Parse error"

parseObExpr :: String -> ObExpr
parseObExpr = obexpr . scanObTokens
}
