module Data.List
  ( sort, sortBy, insert, insertBy, nub, nubBy, delete, deleteBy, (\\),
    find, partition, intersperse, intercalate, isPrefixOf, isSuffixOf
  ) where

--  The list utilities of the Haskell 2010 report, chapter 20, that the
--  Prelude does not already have.

infix 5 \\

sort :: Ord a => [a] -> [a]
sort = sortBy compare

--  A bottom-up merge sort, stable: of two elements that compare EQ,
--  the one first in the list stays first.
sortBy :: (a -> a -> Ordering) -> [a] -> [a]
sortBy cmp xs = mergeAll (map (\x -> [x]) xs)
  where mergeAll []   = []
        mergeAll [ys] = ys
        mergeAll yss  = mergeAll (mergePairs yss)
        mergePairs (l:r:rest) = merge l r : mergePairs rest
        mergePairs yss        = yss
        merge [] rs = rs
        merge ls [] = ls
        merge (l:ls) (r:rs) = case cmp l r of
                                GT -> r : merge (l:ls) rs
                                _  -> l : merge ls (r:rs)

insert :: Ord a => a -> [a] -> [a]
insert = insertBy compare

insertBy :: (a -> a -> Ordering) -> a -> [a] -> [a]
insertBy cmp x []     = [x]
insertBy cmp x (y:ys) = case cmp x y of
                          GT -> y : insertBy cmp x ys
                          _  -> x : y : ys

nub :: Eq a => [a] -> [a]
nub = nubBy (==)

nubBy :: (a -> a -> Bool) -> [a] -> [a]
nubBy eq []     = []
nubBy eq (x:xs) = x : nubBy eq (filter (\y -> not (eq x y)) xs)

delete :: Eq a => a -> [a] -> [a]
delete = deleteBy (==)

deleteBy :: (a -> a -> Bool) -> a -> [a] -> [a]
deleteBy eq x []     = []
deleteBy eq x (y:ys) = if eq x y then ys else y : deleteBy eq x ys

(\\) :: Eq a => [a] -> [a] -> [a]
(\\) xs ys = foldl (flip delete) xs ys

find :: (a -> Bool) -> [a] -> Maybe a
find p []     = Nothing
find p (x:xs) = if p x then Just x else find p xs

partition :: (a -> Bool) -> [a] -> ([a], [a])
partition p xs = (filter p xs, filter (not . p) xs)

intersperse :: a -> [a] -> [a]
intersperse sep []     = []
intersperse sep [x]    = [x]
intersperse sep (x:xs) = x : sep : intersperse sep xs

intercalate :: [a] -> [[a]] -> [a]
intercalate xs xss = concat (intersperse xs xss)

isPrefixOf :: Eq a => [a] -> [a] -> Bool
isPrefixOf []     _      = True
isPrefixOf _      []     = False
isPrefixOf (x:xs) (y:ys) = x == y && isPrefixOf xs ys

isSuffixOf :: Eq a => [a] -> [a] -> Bool
isSuffixOf xs ys = isPrefixOf (reverse xs) (reverse ys)
