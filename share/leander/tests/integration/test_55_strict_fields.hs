module test_55_strict_fields where

--  Strictness flags on constructor fields are accepted, and have no
--  effect yet (#188; #201 is to make them strict).

data SfPair = SfPair !Int Int

data SfOne a = SfOne !a

data SfBox a = SfBox !(Maybe a) | SfEmpty

data SfStack a = SfStack { sfFocus :: !a, sfUp :: [a], sfDown :: [a] }

sfFirst :: SfPair -> Int
sfFirst (SfPair x _) = x

sfPair = sfFirst (SfPair 3 4)
sfOne = case SfOne 9 of { SfOne n -> n }
sfBox = case SfBox (Just 5) of { SfBox (Just n) -> n; _ -> 0 }
sfFocused = sfFocus (SfStack 7 [] [8])
