module FixLeft where
-- Declares (<+>) infixl 6 and (|>) infixl 1, where FixRight declares its
-- own (<+>) infixr 6, and UseFixities its own (|>) with no fixity.  A
-- fixity belongs to the operator, so each parses by its own (#164).

infixl 6 <+>
infixl 1 |>

(<+>) :: Int -> Int -> Int
a <+> b = a - b

(|>) :: Int -> Int -> Int
a |> b = a - b

leftUse :: Int
leftUse = 10 <+> 3 <+> 2
