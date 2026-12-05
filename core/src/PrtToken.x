{
{-# OPTIONS_GHC -w #-}
module PrtToken (PtToken(..),scanPtTokens) where

import BoolForm
import BFormParser
import ObExpr (Event)
}

%wrapper "basic"

$upper = [A-Z]
$nameRest = [a-zA-Z0-9_]
@event = $upper $nameRest*
$symbols = [ & \| \~ \( \) ]
$eol   = [\n]

tokens :-

  $eol                             ;
  $white+                          ;
  [@]                              { \s -> PtTokenEps }
  [\$]                             { \s -> PtTokenDel }
  [\+]                             { \s -> PtTokenAlt }
  [\.]                             { \s -> PtTokenCat }
  [\*]                             { \s -> PtTokenStar }
  \(                               { \s -> PtTokenLParen }
  \)                               { \s -> PtTokenRParen }
  @event                           { PtTokenSym }
  "?" [$symbols $nameRest \-]+     { \s -> PtTokenTest ((parseBForm . tail) s) }

{

data PtToken = PtTokenEps
             | PtTokenDel
             | PtTokenSym Event
             | PtTokenTest BForm
             | PtTokenAlt
             | PtTokenCat
             | PtTokenStar
             | PtTokenLParen
             | PtTokenRParen
             deriving (Eq,Show)

scanPtTokens = alexScanTokens

}
