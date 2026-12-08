module ReNone where
-- No export list: only this module's own declarations are exported, not
-- what it imported (#168).
import ReBase

reNoneOwn :: Int
reNoneOwn = reBaseValue + 1
