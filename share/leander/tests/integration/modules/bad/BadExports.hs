module BadExports where
-- Foreign exports a module may not declare (ADR 0004, section 1).

foreign export ccall "plain" f :: Int -> Int
foreign export skit "no name" f :: Int -> Int
foreign export skit "context" g :: Num a => a -> a
foreign export skit "general" h :: a -> a
foreign export skit "maybe" m :: Maybe Int
foreign export skit "action" k :: IO Int -> Int
foreign export skit "function" ap :: (Int -> Int) -> Int
foreign export skit "twice" f :: Int -> Int
foreign export skit "twice" f :: Int -> Int

f :: Int -> Int
f x = x

g x = x

h x = x

m = Just 1

k a = 0

ap f = f 1
