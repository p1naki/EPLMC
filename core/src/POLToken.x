{
-- | Maintained Alex source for located EPL tokens. The public scanner returns
-- structured errors; it does not call the wrapper's exception-based scanner.
module POLToken (EPLToken(..),scanPOLTokens) where
import EPLInput
}

%wrapper "posn"

$digit = [0-9]
$nameStart = [a-zA-Z_]
$nameRest = [a-zA-Z0-9_]
@integer = \-? $digit+
@name = $nameStart $nameRest*

tokens :-

  $white+                       ;
  "true"                        { symbol Truth }
  "false"                       { symbol Falsity }
  "know"                        { symbol Know }
  "observe"                     { symbol Observe }
  "update"                      { symbol Update }
  "&"                           { symbol And }
  "|"                           { symbol Or }
  "~"                           { symbol Negate }
  "("                           { symbol LParen }
  ")"                           { symbol RParen }
  "["                           { symbol LBracket }
  "]"                           { symbol RBracket }
  ","                           { symbol Comma }
  "+"                           { symbol Plus }
  "."                           { symbol Dot }
  "*"                           { symbol Star }
  "@"                           { symbol At }
  "$"                           { symbol Dollar }
  @integer                      { integer }
  @name                         { name }

{

-- | Preserve Alex's coordinates in the shared, generator-independent type.
sourcePosition :: AlexPosn -> SourcePos
sourcePosition (AlexPn offset line column) = SourcePos offset line column

-- | Fixed punctuation and keywords retain their original spelling.
symbol :: EPLSymbol -> AlexPosn -> String -> ParseResult EPLToken
symbol kind pos spelling =
    Right (SymbolToken (Located (sourcePosition pos) spelling kind))

-- | Signed decimal identifiers are checked before conversion to Int.
integer :: AlexPosn -> String -> ParseResult EPLToken
integer pos = integerToken (sourcePosition pos)

-- | Names are case sensitive. The grammar checks lowercase proposition names
-- and uppercase event names; protocol names retain their existing syntax.
name :: AlexPosn -> String -> ParseResult EPLToken
name pos spelling =
    Right (NameToken (Located (sourcePosition pos) spelling spelling))

-- | Scan the complete input, returning the first lexical failure or all
-- tokens followed by a located EOF. Keywords win equal-length matches;
-- longer identifiers such as "know_more" remain names.
scanPOLTokens :: String -> ParseResult [EPLToken]
scanPOLTokens input = scan (alexStartPos, '\n', [], input)
  where
    scan current@(pos,_,_,remaining) = case alexScan current 0 of
        AlexEOF -> do
            end <- symbol EndInput pos ""
            Right [end]
        AlexError (badPos,_,_,badInput) ->
            Left (ParseError (sourcePosition badPos) (take 1 badInput)
                   "Unrecognized EPL input character")
        AlexSkip next _ -> scan next
        AlexToken next len action -> do
            token <- action pos (take len remaining)
            rest <- scan next
            Right (token : rest)

}
