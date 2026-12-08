module BadNotReExported where
-- ReNone has no export list, so it exports only its own declarations:
-- reBaseValue, which it imported, does not reach this module (#168).
import ReNone

badNotReExported :: Int
badNotReExported = reBaseValue
