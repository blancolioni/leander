module BadEmptyPrelude where
-- Imports nothing from the Prelude, then uses its length (#163).
import Prelude ()

emptyLength = length [1]
