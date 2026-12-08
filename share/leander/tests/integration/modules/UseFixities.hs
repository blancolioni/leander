module UseFixities where
-- Each operator parses by its own fixity, which comes with it through an
-- import and only with it (#164).
import FixLeft (leftUse)
import FixRight

useFixities :: Bool
useFixities = leftUse == 5 && rightUse == 9
              && 10 <+> 3 <+> 2 == 9
              && (2 * 10 |> 3) == 14

-- No fixity declaration, so infixl 9, whatever FixLeft says of its own
-- (|>), which is infixl 1.
(|>) :: Int -> Int -> Int
a |> b = a - b
