{
{-# OPTIONS_GHC -w #-}
module ObToken (ObToken(..),scanObTokens) where
import ObExpr
}

%wrapper "basic"

$upper = [A-Z]
$nameRest = [a-zA-Z0-9_]
@event = $upper $nameRest*
$eol   = [\n]

tokens :-

  $eol                          ;
  $white+                       ;
  [@]                           { \s -> ObTokenEps }
  [\$]                          { \s -> ObTokenDel }
  [\+]                          { \s -> ObTokenAlt }
  [\.]                          { \s -> ObTokenCat }
  [\*]                          { \s -> ObTokenStar }
  \(                            { \s -> ObTokenLParen }
  \)                            { \s -> ObTokenRParen }
  @event                        { ObTokenSym }

{

data ObToken = ObTokenEps
             | ObTokenDel
             | ObTokenSym Event
             | ObTokenAlt
             | ObTokenCat
             | ObTokenStar
             | ObTokenLParen
             | ObTokenRParen
             deriving (Eq,Show)

scanObTokens = alexScanTokens

}
