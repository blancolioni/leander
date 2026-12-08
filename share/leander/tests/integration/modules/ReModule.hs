module ReModule (module ReBase, reModuleOwn) where
-- "module ReBase" re-exports everything the import brought in (#162).
import ReBase

reModuleOwn :: Int
reModuleOwn = 2
