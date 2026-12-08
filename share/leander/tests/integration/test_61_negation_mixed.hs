module test_61_negation_mixed where

--  A negation after an operator that binds as tightly or more needs
--  parentheses (Haskell 2010, section 10.6; #205).

negMixed :: Int
negMixed = 3 * - 2
