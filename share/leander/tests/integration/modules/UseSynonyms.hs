module UseSynonyms where
-- Two modules declare a synonym Count.  Each import brings in its own,
-- bare or qualified as the import says (#164).
import SynA (countA)
import SynB
import qualified SynA as A

total :: A.Count
total = countA + 1

items :: Count
items = countB ++ [3]

useSynonyms :: Bool
useSynonyms = total == 4 && length items == 3
