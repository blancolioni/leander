module BadReOnlyHidden where
-- ReOnly re-exports module ReBase, but its import of ReBase did not bring
-- reHidden into scope, so reHidden is not re-exported (#162).
import ReOnly

badReOnlyHidden :: Int
badReOnlyHidden = reHidden
