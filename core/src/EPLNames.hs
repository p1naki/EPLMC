-- | Case-sensitive names used by the maintained input parsers. Propositions
-- start with a lowercase ASCII letter; events start with an uppercase one.
-- Subsequent characters may be ASCII letters, digits, or underscores.
module EPLNames (isPropositionName, isEventName) where

-- | EPL keywords retain their grammatical meanings rather than naming facts.
isPropositionName :: String -> Bool
isPropositionName name@(first:rest) = first `elem` ['a'..'z']
    && all nameCharacter rest
    && name `notElem` ["true", "false", "know", "observe", "update"]
isPropositionName [] = False

-- | An event name is one atomic observation, regardless of its length.
isEventName :: String -> Bool
isEventName (first:rest) = first `elem` ['A'..'Z'] && all nameCharacter rest
isEventName [] = False

nameCharacter :: Char -> Bool
nameCharacter c = c `elem` ['a'..'z'] ++ ['A'..'Z'] ++ ['0'..'9'] ++ "_"
