module Data.Map
  ( Map, empty, singleton, fromList, toList, insert, insertWith, delete,
    adjust, alter, lookup, findWithDefault, member, size, null, map,
    filter, foldr, foldrWithKey, keys, elems, union, unionWith, (!)
  ) where

--  Finite maps from ordered keys to values, as a weight-balanced binary
--  tree (Adams, "Functional Pearls: Efficient sets -- a balancing act",
--  1993), the same shape as the containers package's (#216). Several
--  names are the Prelude's too, so a program imports this module
--  qualified:
--
--    import qualified Data.Map as M
--
--  and since a qualified operator can't be written infix yet (#165), it
--  writes (M.!) m k rather than m M.! k.

import Prelude hiding (lookup, map, filter, foldr, null)

infixl 9 !

--  A Bin holds the size of the tree it heads. Every key in its left
--  subtree is less than its own, and every key in its right subtree
--  greater.
data Map k a = Tip | Bin Int k a (Map k a) (Map k a)

instance (Eq k, Eq a) => Eq (Map k a) where
  m1 == m2 = size m1 == size m2 && toList m1 == toList m2

instance (Show k, Show a) => Show (Map k a) where
  showsPrec d m =
    showParen (d > 10) (showString "fromList " . showAssocs (toList m))

--  shows, for the instance above: a method whose type has an argument
--  before the class's type, as showsPrec's has, fails at run time when
--  it needs a dictionary built from the instance's context, here
--  Show (k, a) (#230).  A function of its own builds it.
showAssocs :: (Show k, Show a) => [(k, a)] -> ShowS
showAssocs = shows

instance Functor (Map k) where
  fmap = map

-- Construction

empty :: Map k a
empty = Tip

singleton :: k -> a -> Map k a
singleton k x = Bin 1 k x Tip Tip

fromList :: Ord k => [(k, a)] -> Map k a
fromList = foldl (\m (k, x) -> insert k x m) empty

-- Queries

size :: Map k a -> Int
size Tip               = 0
size (Bin n _ _ _ _) = n

null :: Map k a -> Bool
null Tip = True
null _   = False

lookup :: Ord k => k -> Map k a -> Maybe a
lookup _ Tip = Nothing
lookup k (Bin _ kx x l r) =
  case compare k kx of
    LT -> lookup k l
    GT -> lookup k r
    EQ -> Just x

member :: Ord k => k -> Map k a -> Bool
member k m = case lookup k m of
               Nothing -> False
               Just _  -> True

findWithDefault :: Ord k => a -> k -> Map k a -> a
findWithDefault d k m = case lookup k m of
                          Nothing -> d
                          Just x  -> x

(!) :: Ord k => Map k a -> k -> a
m ! k = case lookup k m of
          Nothing -> error "Data.Map.!: given key is not an element in the map"
          Just x  -> x

-- Updates

insert :: Ord k => k -> a -> Map k a -> Map k a
insert = insertWith const

--  insertWith f k x m puts f x y under k, where y is what m has there.
insertWith :: Ord k => (a -> a -> a) -> k -> a -> Map k a -> Map k a
insertWith _ k x Tip = singleton k x
insertWith f k x (Bin n ky y l r) =
  case compare k ky of
    LT -> balance ky y (insertWith f k x l) r
    GT -> balance ky y l (insertWith f k x r)
    EQ -> Bin n k (f x y) l r

delete :: Ord k => k -> Map k a -> Map k a
delete _ Tip = Tip
delete k (Bin _ kx x l r) =
  case compare k kx of
    LT -> balance kx x (delete k l) r
    GT -> balance kx x l (delete k r)
    EQ -> glue l r

adjust :: Ord k => (a -> a) -> k -> Map k a -> Map k a
adjust _ _ Tip = Tip
adjust f k (Bin n kx x l r) =
  case compare k kx of
    LT -> Bin n kx x (adjust f k l) r
    GT -> Bin n kx x l (adjust f k r)
    EQ -> Bin n kx (f x) l r

--  alter f k m asks f what k should hold, given what it holds now:
--  Nothing for an absent key, or to remove one.
alter :: Ord k => (Maybe a -> Maybe a) -> k -> Map k a -> Map k a
alter f k Tip = case f Nothing of
                  Nothing -> Tip
                  Just x  -> singleton k x
alter f k (Bin n kx x l r) =
  case compare k kx of
    LT -> balance kx x (alter f k l) r
    GT -> balance kx x l (alter f k r)
    EQ -> case f (Just x) of
            Just y  -> Bin n kx y l r
            Nothing -> glue l r

-- Combination

--  Left-biased: a key in both maps keeps the first map's value.
union :: Ord k => Map k a -> Map k a -> Map k a
union = unionWith const

--  unionWith f m1 m2 puts f x1 x2 under a key that m1 has as x1 and m2
--  as x2.
unionWith :: Ord k => (a -> a -> a) -> Map k a -> Map k a -> Map k a
unionWith f m1 m2 =
  foldrWithKey (\k x m -> insertWith (\new old -> f old new) k x m) m1 m2

-- Traversal

map :: (a -> b) -> Map k a -> Map k b
map _ Tip = Tip
map f (Bin n kx x l r) = Bin n kx (f x) (map f l) (map f r)

filter :: (a -> Bool) -> Map k a -> Map k a
filter _ Tip = Tip
filter p (Bin _ kx x l r)
  | p x       = link kx x (filter p l) (filter p r)
  | otherwise = merge (filter p l) (filter p r)

--  In ascending order of key.
foldr :: (a -> b -> b) -> b -> Map k a -> b
foldr f = foldrWithKey (\_ x z -> f x z)

foldrWithKey :: (k -> a -> b -> b) -> b -> Map k a -> b
foldrWithKey _ z Tip = z
foldrWithKey f z (Bin _ kx x l r) =
  foldrWithKey f (f kx x (foldrWithKey f z r)) l

-- Conversion, each in ascending order of key

toList :: Map k a -> [(k, a)]
toList = foldrWithKey (\k x xs -> (k, x) : xs) []

keys :: Map k a -> [k]
keys = foldrWithKey (\k _ ks -> k : ks) []

elems :: Map k a -> [a]
elems = foldr (:) []

-- Balancing

--  A tree is balanced when neither subtree is more than delta times the
--  size of the other. A rotation that restores it is single when the
--  outer grandchild is at least ratio times the inner, and double
--  otherwise.
delta :: Int
delta = 3

ratio :: Int
ratio = 2

--  A Bin of l and r, which are balanced against each other.
bin :: k -> a -> Map k a -> Map k a -> Map k a
bin k x l r = Bin (size l + size r + 1) k x l r

--  A Bin of l and r, where one of them has grown or shrunk by at most
--  one entry since they were balanced.
balance :: k -> a -> Map k a -> Map k a -> Map k a
balance k x l r
  | sl + sr <= 1    = Bin sx k x l r
  | sr > delta * sl = rotateL k x l r
  | sl > delta * sr = rotateR k x l r
  | otherwise       = Bin sx k x l r
  where sl = size l
        sr = size r
        sx = sl + sr + 1

rotateL :: k -> a -> Map k a -> Map k a -> Map k a
rotateL k x l r@(Bin _ _ _ ly ry)
  | size ly < ratio * size ry = singleL k x l r
  | otherwise                 = doubleL k x l r

rotateR :: k -> a -> Map k a -> Map k a -> Map k a
rotateR k x l@(Bin _ _ _ ly ry) r
  | size ry < ratio * size ly = singleR k x l r
  | otherwise                 = doubleR k x l r

singleL :: k -> a -> Map k a -> Map k a -> Map k a
singleL k1 x1 t1 (Bin _ k2 x2 t2 t3) = bin k2 x2 (bin k1 x1 t1 t2) t3

singleR :: k -> a -> Map k a -> Map k a -> Map k a
singleR k1 x1 (Bin _ k2 x2 t1 t2) t3 = bin k2 x2 t1 (bin k1 x1 t2 t3)

doubleL :: k -> a -> Map k a -> Map k a -> Map k a
doubleL k1 x1 t1 (Bin _ k2 x2 (Bin _ k3 x3 t2 t3) t4) =
  bin k3 x3 (bin k1 x1 t1 t2) (bin k2 x2 t3 t4)

doubleR :: k -> a -> Map k a -> Map k a -> Map k a
doubleR k1 x1 (Bin _ k2 x2 t1 (Bin _ k3 x3 t2 t3)) t4 =
  bin k3 x3 (bin k2 x2 t1 t2) (bin k1 x1 t3 t4)

--  Every key in l is less than k, and every key in r greater; l and r
--  may be of any sizes.
link :: k -> a -> Map k a -> Map k a -> Map k a
link kx x Tip r = insertMin kx x r
link kx x l Tip = insertMax kx x l
link kx x l@(Bin sl ky y ly ry) r@(Bin sr kz z lz rz)
  | delta * sl < sr = balance kz z (link kx x l lz) rz
  | delta * sr < sl = balance ky y ly (link kx x ry r)
  | otherwise       = bin kx x l r

insertMax :: k -> a -> Map k a -> Map k a
insertMax kx x Tip = singleton kx x
insertMax kx x (Bin _ ky y l r) = balance ky y l (insertMax kx x r)

insertMin :: k -> a -> Map k a -> Map k a
insertMin kx x Tip = singleton kx x
insertMin kx x (Bin _ ky y l r) = balance ky y (insertMin kx x l) r

--  Every key in l is less than every key in r; l and r may be of any
--  sizes.
merge :: Map k a -> Map k a -> Map k a
merge Tip r = r
merge l Tip = l
merge l@(Bin sl kx x lx rx) r@(Bin sr ky y ly ry)
  | delta * sl < sr = balance ky y (merge l ly) ry
  | delta * sr < sl = balance kx x lx (merge rx r)
  | otherwise       = glue l r

--  Every key in l is less than every key in r, and l and r are balanced
--  against each other.
glue :: Map k a -> Map k a -> Map k a
glue Tip r = r
glue l Tip = l
glue l r
  | size l > size r = case deleteFindMax l of
                        ((km, m), l') -> balance km m l' r
  | otherwise       = case deleteFindMin r of
                        ((km, m), r') -> balance km m l r'

deleteFindMin :: Map k a -> ((k, a), Map k a)
deleteFindMin (Bin _ k x Tip r) = ((k, x), r)
deleteFindMin (Bin _ k x l r)   = case deleteFindMin l of
                                    (km, l') -> (km, balance k x l' r)

deleteFindMax :: Map k a -> ((k, a), Map k a)
deleteFindMax (Bin _ k x l Tip) = ((k, x), l)
deleteFindMax (Bin _ k x l r)   = case deleteFindMax r of
                                    (km, r') -> (km, balance k x l r')
