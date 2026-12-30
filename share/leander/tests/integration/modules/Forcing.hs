module Forcing where
-- Each export's binding forces its whole result (ADR 0004, section 2).
-- Evaluated only to its outermost constructor, as an expression is, none
-- of the first four would fail, and hello would write nothing.

foreign export skit "partial" partial :: [Int]
foreign export skit "doubles" doubles :: [Double]
foreign export skit "deep" deep :: (Int, [Char])
foreign export skit "endless" endless :: [Int]
foreign export skit "hello" hello :: IO ()
foreign export skit "pairs" pairs :: Int -> [(Int, Bool)]
foreign export skit "answer" answer :: Int -> Int -> IO Int

partial :: [Int]
partial = [1, error "boom"]

doubles :: [Double]
doubles = [1.5, error "boom"]

deep :: (Int, [Char])
deep = (1, 'a' : error "deep")

endless :: [Int]
endless = ones where ones = 1 : ones

hello :: IO ()
hello = putStrLn "hello"

pairs :: Int -> [(Int, Bool)]
pairs n = map (\i -> (i, even i)) [1 .. n]

answer :: Int -> Int -> IO Int
answer x y = putStrLn "answering" >> return (x * y)
