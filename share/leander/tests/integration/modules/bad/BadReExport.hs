module BadReExport (module Data.Tally, thing) where
thing :: Int
thing = 1
