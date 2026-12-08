module test_61_negation where

--  Prefix negation (Haskell 2010, sections 3.4, 3.5 and 3.17; #205).

negLeading :: Int
negLeading = -3 + 10

negLoose :: Int
negLoose = - 2 * 3 + 10

negSection :: Int
negSection = (- 3) + 10

negOperator :: Int
negOperator = (-) 10 3

negWhole :: Int -> Int
negWhole x = - (x + 1)

negApplied :: Int
negApplied = negWhole 4

negList :: Int
negList = sum [-1, - 2, 5]

negCompare :: Bool
negCompare = 3 > - 4 && - 4 < 3

negPattern :: Int -> Int
negPattern (-1) = 10
negPattern n = n

negPatterns :: Int
negPatterns = negPattern (negate 1) + negPattern 3

negCase :: Int -> Int
negCase n = case n of
  -1 -> 100
  -2 -> 200
  _ -> 0

negCases :: Int
negCases = negCase (0 - 2) + negCase 5
