module test_63_invalid_pattern where

--  Only a constructor can be applied in a pattern: each of these is
--  reported where it is, and the module goes on to the next (#237).
--  Nothing uses the variables they would bind, which are lost.

badApply (g x) = 0

badNegate (- x) = 0

badLambda n = case n of
    (\y -> y) -> 1
    _ -> 0

badBind m = do
    (g x) <- m
    return 0

good = 1
