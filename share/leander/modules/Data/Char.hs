module Data.Char
  ( isSpace, isAlpha, isAlphaNum, isDigit, isUpper, isLower,
    toUpper, toLower, ord, chr
  ) where

--  The character utilities of the Haskell 2010 report, chapter 16, for
--  ASCII: Leander's Char has no Unicode tables.
--
--  The Prelude keeps its own isSpace, isAlpha and isAlphaNum for words
--  and lex, and does not export them.  Until a module's names are
--  separate from the Prelude's (#166), the ones declared here share
--  their keys, so they must stay identical to the Prelude's.

isSpace :: Char -> Bool
isSpace c = c == ' ' || c == '\t' || c == '\n' || c == '\r' || c == '\f'
            || c == '\v' || c == '\xa0'

isAlpha :: Char -> Bool
isAlpha c = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')

isAlphaNum :: Char -> Bool
isAlphaNum c = isAlpha c || isDigit c

isDigit :: Char -> Bool
isDigit c = c >= '0' && c <= '9'

isUpper :: Char -> Bool
isUpper c = c >= 'A' && c <= 'Z'

isLower :: Char -> Bool
isLower c = c >= 'a' && c <= 'z'

toUpper :: Char -> Char
toUpper c = if isLower c then chr (ord c - ord 'a' + ord 'A') else c

toLower :: Char -> Char
toLower c = if isUpper c then chr (ord c - ord 'A' + ord 'a') else c

ord :: Char -> Int
ord = fromEnum

chr :: Int -> Char
chr = toEnum
