-- A record field can't be a list.
module ListInTuple where

type Row = Int -> (Int, [Int])
