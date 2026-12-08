module SelfQual where
-- A module qualifies its own names with its own name (#221), before
-- and after they are declared.

infixl 6 <+>
(<+>) :: Int -> Int -> Int
a <+> b = a - b

selfQualValues :: Bool
selfQualValues = SelfQual.later 2 == 4
                 && (SelfQual.<+>) 5 1 == 4
                 && 10 SelfQual.<+> 3 SelfQual.<+> 2 == 5
                 && SelfQual.selfQualTypes (SelfQual.Circle 3)

selfQualTypes :: SelfQual.Shape -> Bool
selfQualTypes (SelfQual.Circle r) = r == 3
selfQualTypes _ = False

data Shape = Circle Int | Square Int

later :: Int -> Int
later x = x * 2
