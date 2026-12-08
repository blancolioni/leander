module test_58_as_expression where

--  An as-pattern is not an expression.

asBad = let x = 1 in x@x
