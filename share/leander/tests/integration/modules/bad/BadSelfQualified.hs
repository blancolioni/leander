module BadSelfQualified where
-- Qualifying with its own name does not make a missing name (#221).

missing :: Int
missing = BadSelfQualified.nowhere
