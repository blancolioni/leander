module test_66_expression_signatures where

--  Expression signatures, e :: t (Haskell 2010, section 3.16; #196).

esRead = (read "12" :: Int) + 1 == 13

esEmpty = null ([] :: [Int])

esWhere = total == 6
  where total = sum ([1, 2, 3] :: [Int])

esGuard n
  | (n :: Int) > 0 = "positive"
  | otherwise      = "not positive"

esDo = case (do { x <- Just 3; return (x :: Int) }) of
  Just 3 -> True
  _      -> False

esPolymorphic = (id :: a -> a) True

esAll = esRead && esEmpty && esWhere && esGuard 2 == "positive"
        && esGuard 0 == "not positive" && esDo && esPolymorphic
