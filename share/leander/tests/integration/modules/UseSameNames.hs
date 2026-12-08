module UseSameNames where
-- Imports two modules that declare the same names, and reaches each
-- one's with a qualifier (#166).
import SameNameA (sameA)
import SameNameB (sameB)
import qualified SameNameA as A
import qualified SameNameB as B

useSame :: Bool
useSame = sameA == 12 && sameB == 40
          && A.helper 1 == 2 && B.helper 1 == 2
          && (A.<+>) 2 3 == 5 && (B.<+>) 2 3 == 6
