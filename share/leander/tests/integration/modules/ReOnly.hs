module ReOnly (module ReBase) where
-- Only what the import made visible unqualified is re-exported: reHidden
-- is not (#162).
import ReBase (reBaseValue, ReShape(..))
