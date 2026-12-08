module BadQualifiedOperator where
-- Names an operator its qualified import doesn't have (#165).
import qualified FixLeft as L

badSum :: Int
badSum = 1 L.<-> 2
