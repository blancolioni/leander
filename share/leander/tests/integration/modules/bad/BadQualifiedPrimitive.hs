module BadQualifiedPrimitive where
-- Int is the Prelude's, not every module's (#224).
import qualified FixLeft as L

badInt :: L.Int
badInt = 1
