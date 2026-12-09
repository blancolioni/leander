module test_69_constrained_methods where

--  A class method with a context of its own, in a type variable the
--  class does not bind (#247).

class Conv a where
  conv :: Num b => a -> b
  plus1 :: Num b => a -> b
  plus1 x = conv x + 1

data Box = Box Int

instance Conv Box where
  conv (Box n) = fromIntegral n

instance Conv a => Conv [a] where
  conv xs = sum (map conv xs)

--  Defined in the instance.
cmInstance = conv (Box 3) + 1 == 4

--  From the class's default, which calls the instance's method.
cmDefault = plus1 (Box 3) == 4

--  In an instance with a context of its own.
cmContext = conv [Box 1, Box 2, Box 3] == 6
            && plus1 [[Box 1], [Box 2]] == 4

--  Each use supplies its own dictionary.
cmTwice = (conv (Box 2), conv (Box 5) + 1) == (2, 6)

class Holder f where
  has :: Eq a => a -> f a -> Bool
  count :: Ord a => a -> f a -> Int

data Two a = Two a a

instance Holder Two where
  has x (Two a b) = x == a || x == b
  count x (Two a b) = length (filter (\y -> y <= x) [a, b])

instance Holder Maybe where
  has x (Just y) = x == y
  has x Nothing = False
  count x m = if has x m then 1 else 0

--  A class over a type constructor, and a context whose superclass
--  (Eq, from Ord) the method uses.
cmHolder = has 2 (Two 1 2) && not (has 3 (Two 1 2)) && has 4 (Just 4)
           && count 2 (Two 1 3) == 1 && count 5 (Just 5) == 1

--  A default that uses a superclass of its method's own context: Ord b
--  for (<), from Integral b (#192).
class Signed a where
  below :: Integral b => a -> b -> Bool
  below _ n = n < 0
  same :: Ord b => a -> b -> Bool
  same _ n = n == n

instance Signed Box

cmDefaultSuper = below (Box 1) (negate 2) && not (below (Box 1) 3)
                 && same (Box 1) 'x'
