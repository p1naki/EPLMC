{
{-# OPTIONS_GHC -w #-}
module BoolToken (BFToken(..),scanBFTokens) where
import BoolForm
import EPLNames (isPropositionName)
}

%wrapper "basic"

$digit = [0-9]
$lower = [a-z]
$nameRest = [a-zA-Z0-9_]
@name = $lower $nameRest*
$eol   = [\n]

tokens :-

  $eol                          ;
  $white+                       ;
  [&]                           { \s -> BFTokenAnd }
  [\|]                          { \s -> BFTokenOr }
  [\~]                          { \s -> BFTokenNeg }
  \(                            { \s -> BFTokenLParen }
  \)                            { \s -> BFTokenRParen }
  \-? $digit+                   { \s -> BFTokenSym ((P . read) s) }
  @name                         { namedProposition }

{

-- | Named facts also work inside protocol tests. Keywords remain reserved.
namedProposition :: String -> BFToken
namedProposition name
    | isPropositionName name = BFTokenSym (NamedProp name)
    | otherwise = error "Reserved EPL keyword used as a proposition name"

data BFToken = BFTokenSym Proposition
             | BFTokenAnd
             | BFTokenOr
             | BFTokenNeg
             | BFTokenLParen
             | BFTokenRParen
             deriving (Eq,Show)

scanBFTokens = alexScanTokens

}
