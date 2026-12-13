module BadExportImported where
-- "full" is already an export of a module imported here.

import Exports

wide :: Int -> Int
wide n = n

foreign export skit "full" wide :: Int -> Int
