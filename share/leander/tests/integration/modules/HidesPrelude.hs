module HidesPrelude where
-- An explicit Prelude import replaces the implicit one (#163): this
-- module hides the Prelude's lookup, declares its own, and reaches the
-- Prelude's with a qualifier.
import Prelude hiding (lookup)

lookup :: Int -> [(Int, b)] -> Maybe b
lookup k xs = Prelude.lookup (k + 1) xs

hidesOwn :: Bool
hidesOwn = lookup 1 [(1, 'a'), (2, 'b')] == Just 'b'

hidesQualified :: Bool
hidesQualified = Prelude.lookup 1 [(1, 'a'), (2, 'b')] == Just 'a'
