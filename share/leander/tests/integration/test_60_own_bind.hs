module test_60_own_bind where

--  Declares names that generated code uses -- (>>=), (>>), concatMap,
--  enumFromTo -- and keeps the Prelude's for that code (#222).

import Prelude hiding ((>>=), (>>), concatMap, enumFromTo)

(>>=) :: Int -> Int -> Int
a >>= b = a - b

(>>) :: Int -> Int -> Int
a >> b = a * b

concatMap :: Int -> Int
concatMap n = n + 100

enumFromTo :: Int -> Int -> Int
enumFromTo a b = a + b

obOwn :: Bool
obOwn = (10 >>= 3) == 7 && (2 >> 5) == 10
        && concatMap 1 == 101 && enumFromTo 2 3 == 5

obDo :: Bool
obDo = (do x <- Just 3
           Just 4
           return (x + 1)) == Just 4

obComprehension :: Bool
obComprehension = [x * 2 | x <- [1, 2, 3]] == [2, 4, 6]

obRange :: Bool
obRange = [1 .. 4] == [1, 2, 3, 4]
