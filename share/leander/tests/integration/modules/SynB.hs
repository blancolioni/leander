module SynB where
-- Declares its own Count, which is not SynA's (#164).

type Count = [Int]

countB :: Count
countB = [1, 2]
