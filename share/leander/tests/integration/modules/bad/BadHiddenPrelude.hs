module BadHiddenPrelude where
-- Hides the Prelude's map, then uses it (#163).
import Prelude hiding (map)

hiddenMapped :: [Int]
hiddenMapped = map id [1]
