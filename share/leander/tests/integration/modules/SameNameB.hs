module SameNameB where
-- Declares helper and (<+>), as SameNameA does too.  Each module's own
-- uses reach its own, in one handle (#166).

helper :: Int -> Int
helper n = n * 2

(<+>) :: Int -> Int -> Int
a <+> b = a * b

sameB :: Int
sameB = helper 10 <+> 2
