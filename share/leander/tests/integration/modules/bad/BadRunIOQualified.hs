module BadRunIOQualified where
-- The Prelude's runIO is not reached by its qualified name either: only
-- code the driver generates holds it (#256).

ranOutsideQualified :: Int
ranOutsideQualified = Prelude.runIO (return 1)
