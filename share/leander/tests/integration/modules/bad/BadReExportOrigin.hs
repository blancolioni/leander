module BadReExportOrigin where
-- A re-exported name is reached through the module that re-exports it,
-- not through a module this one never imported.
import ReModule

badReExportOrigin :: Int
badReExportOrigin = ReBase.reBaseValue
