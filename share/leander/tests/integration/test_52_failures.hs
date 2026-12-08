module test_52_failures where

--  Failures a host gets as values (issue #194).

firstOf :: [a] -> a
firstOf (x:_) = x

sign :: Int -> Int
sign n | n > 0 = 1
       | n < 0 = negate 1

countDown :: Int -> Int
countDown n = if n == 0 then 0 else countDown (n - 1)

foreign import skit "#testFails" fails :: Int -> Int
