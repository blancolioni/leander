module UseQualifiedOps where
-- Qualified operators written infix and in sections, each with the
-- fixity its module gave it (#165).
import qualified FixLeft as L
import qualified FixRight as R
import qualified Data.Map as M
import Prelude
import qualified Prelude as P

useQualifiedInfix :: Bool
useQualifiedInfix = 10 L.<+> 3 L.<+> 2 == 5
                    && 10 R.<+> 3 R.<+> 2 == 9
                    && (2 * 10 L.|> 3) == 17
                    && 1 P.+ 2 P.* 3 == 7
                    && letters M.! 2 == 'b'

useQualifiedTicks :: Bool
useQualifiedTicks = 7 `P.div` 2 == 3 && 2 P.+ 7 `P.div` 2 == 5

useQualifiedSections :: Bool
useQualifiedSections = (L.<+> 1) 5 == 4 && (5 L.<+>) 1 == 4
                       && (L.<+>) 5 1 == 4 && map (P.* 2) [1, 2] == [2, 4]

letters :: M.Map Int Char
letters = M.fromList [(1, 'a'), (2, 'b')]
