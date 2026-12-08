module ImportThenOperator where
-- A declaration starting with "(" or "as" after an import is not part of
-- the import (#228): layout ends the import at the line's start.
import qualified Data.Char as C

(|>) :: Int -> Int -> Int
a |> b = a - b

as :: Int
as = 2

importThenOperator :: Bool
importThenOperator = 10 |> 3 == 7 && as == 2 && C.isDigit '7'
