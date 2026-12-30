module test_78_default_none where

--  An empty default declaration turns defaulting off.
default ()

ambiguous = show (1 + 2)
