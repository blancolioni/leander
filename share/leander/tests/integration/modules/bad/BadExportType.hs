module BadExportType where
-- An export's entity must have the export's type.

f :: Int -> Int
f x = x

foreign export skit "wrong" f :: Int -> Bool
