module SameNameA where
-- Declares helper and (<+>), as SameNameB does too.  Each module's own
-- uses reach its own, in one handle (#166).

helper :: Int -> Int
helper n = n + 1

(<+>) :: Int -> Int -> Int
a <+> b = a + b

sameA :: Int
sameA = helper 10 <+> 1
