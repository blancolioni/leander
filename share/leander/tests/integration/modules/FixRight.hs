module FixRight where
-- Declares its own (<+>), infixr 6, where FixLeft's is infixl 6 (#164).

infixr 6 <+>

(<+>) :: Int -> Int -> Int
a <+> b = a - b

rightUse :: Int
rightUse = 10 <+> 3 <+> 2
