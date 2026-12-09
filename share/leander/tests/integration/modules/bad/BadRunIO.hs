module BadRunIO where
-- The Prelude does not export runIO, which is unsafePerformIO (#256).

ranOutside :: Int
ranOutside = runIO (return 1)
