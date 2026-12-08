module BadQualifiedPrelude where
-- Imports the Prelude only qualified, then uses a name bare (#163).
import qualified Prelude as P

qualifiedBare = length [1]
