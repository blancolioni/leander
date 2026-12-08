module test_56_list_comprehensions where

--  List comprehensions (Haskell 2010, section 3.11; #184).

lcSquares = sum [x * x | x <- [1 .. 4]]

lcGuard = length [x | x <- [1 .. 10], x > 6]

lcLet = sum [y | x <- [1 .. 3], let y = x * 10]

lcLetBraces = sum [a + b | x <- [1, 2], let { a = x; b = 100 }]

lcPattern = sum [x | Just x <- [Just 1, Nothing, Just 4, Nothing]]

lcNested = length [(i, j) | i <- [1 .. 3], j <- [i .. 3]]

lcGuardOnly = length [() | 1 > 2] + length [() | 2 > 1]

lcOrder = [10 * i + j | i <- [1, 2], j <- [3, 4]]

lcFirst = head lcOrder

lcLast = last lcOrder

--  The shape of an xmonad configuration's workspace keys.
lcKeys = sum [ f i + m
             | (i, k) <- zip [1, 2] [10, 20]
             , (f, m) <- [(id, k), (negate, 0)] ]

lcInner = sum [sum [y | y <- [1 .. x]] | x <- [1 .. 3]]
