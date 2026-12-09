module test_63_invalid_pattern where

--  Only a constructor can be applied in a pattern: each of these is
--  reported where it is, and the module goes on to the next (#237).

badApply (g x) = x

badNegate (- x) = x

badLambda n = case n of
    (\y -> y) -> 1
    _ -> 0

badBind m = do
    (g x) <- m
    return x

good = 1
