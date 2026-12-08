module ReNamed (reBaseValue, ReShape(..), ReSized(..), reNamedOwn) where
-- Imported entities named in the export list are re-exported (#168).
import ReBase

reNamedOwn :: Int
reNamedOwn = 1
