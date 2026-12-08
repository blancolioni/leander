module test_57_left_sections where

--  Left sections (Haskell 2010, section 3.5; #185).

lsTimes = sum (map (2 *) [1, 2, 3])

lsMinus = (10 -) 3

lsNotEqual = length (filter (3 /=) [1, 3, 5, 3])

lsElem = length (filter (`elem` [2, 4]) [1, 2, 3, 4])

lsBacktick = length (filter (2 `elem`) [[1, 2], [3], [2]])

lsCons = length ((0 :) [1, 2])

lsOperand = (2 * 3 +) 1

lsLeftAssoc = (10 - 2 -) 3

lsParenthesised = ((1 + 2) *) 3

lsApplied = (subtract 1 10 +) 1

lsCompose = ((+ 1) .) (* 2) 5
