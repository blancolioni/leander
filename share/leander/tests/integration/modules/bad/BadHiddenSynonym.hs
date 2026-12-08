module BadHiddenSynonym where
-- Hides the Prelude's String, then uses it (#164).
import Prelude hiding (String)

hiddenString :: String
hiddenString = "no"
