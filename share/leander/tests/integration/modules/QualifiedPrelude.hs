module QualifiedPrelude where
-- Only a qualified Prelude import (#163): Prelude names are written
-- with the alias, and built-in syntax is still in scope.
import qualified Prelude as P

qpSum :: P.Bool
qpSum = (P.==) (P.sum [1, 2, 3]) 6

qpList :: P.Bool
qpList = (P.==) (P.length (1 : [2, 3])) 3

qpTuple :: P.Bool
qpTuple = (P.==) (P.fst (4, ())) 4
