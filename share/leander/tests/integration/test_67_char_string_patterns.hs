module test_67_char_string_patterns where

--  Char and String literal patterns (Haskell 2010, section 3.17; #190).
--  A string pattern is its list of characters, matched one at a time.

vowel 'a' = True
vowel 'e' = True
vowel 'i' = True
vowel 'o' = True
vowel 'u' = True
vowel _   = False

cpVowels = filter vowel "education" == "euaio"

greeting ('h':'e':'l':'l':'o':[]) = "exact"
greeting ('h':'e':rest)           = "he" ++ rest
greeting ('h':_)                  = "h"
greeting s                        = s

cpNested = greeting "hello" == "exact"
           && greeting "help" == "help"
           && greeting "hat" == "h"
           && greeting "yes" == "yes"
           && greeting "" == ""

named "Return" = 13
named "Tab"    = 9
named ""       = 0
named _        = -1

cpString = named "Return" == 13 && named "Tab" == 9 && named "" == 0
           && named "Ret" == -1 && named "Returns" == -1

cpCase c = case c of
  '+' -> "plus"
  '-' -> "minus"
  _   -> "other"

cpCaseString s = case s of
  "yes" -> True
  "y"   -> True
  _     -> False

cpCases = cpCase '+' == "plus" && cpCase '-' == "minus" && cpCase 'x' == "other"
          && cpCaseString "yes" && cpCaseString "y"
          && not (cpCaseString "no") && not (cpCaseString "")

cpTuple ('a', "b") = 1
cpTuple (_, "b")   = 2
cpTuple ('a', _)   = 3
cpTuple _          = 4

cpTuples = cpTuple ('a', "b") == 1 && cpTuple ('x', "b") == 2
           && cpTuple ('a', "c") == 3 && cpTuple ('x', "bb") == 4

--  A key description in the style of xmonad-contrib's EZConfig.
data Key = Key [String] String

parseKey ('M':'-':rest) = addMod "M" (parseKey rest)
parseKey ('S':'-':rest) = addMod "S" (parseKey rest)
parseKey ('C':'-':rest) = addMod "C" (parseKey rest)
parseKey ('<':rest)     = Key [] (takeWhile (/= '>') rest)
parseKey s              = Key [] s

addMod m (Key ms k) = Key (m : ms) k

cpParseKey = case parseKey "M-S-<Return>" of
  Key ["M", "S"] "Return" -> case parseKey "C-x" of
    Key ["C"] "x" -> True
    _             -> False
  _ -> False

cpGuarded c
  | vowel c   = "vowel"
cpGuarded 'y' = "sometimes"
cpGuarded _   = "consonant"

cpGuards = cpGuarded 'a' == "vowel" && cpGuarded 'y' == "sometimes"
           && cpGuarded 'z' == "consonant"

cpLambda = (\('x':_) -> True) "xyz"
