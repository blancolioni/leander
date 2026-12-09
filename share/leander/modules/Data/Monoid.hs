module Data.Monoid
  ( Monoid(..), (<>),
    Endo(..), All(..), Any(..), Sum(..), Product(..), First(..), Last(..)
  ) where

--  Monoids: a type with an associative operation and its unit (#215).
--  As in the base library before Semigroup became Monoid's superclass:
--  (<>) is mappend under another name.

infixr 6 <>

class Monoid a where
  mempty  :: a
  mappend :: a -> a -> a
  mconcat :: [a] -> a

  mconcat = foldr mappend mempty

(<>) :: Monoid m => m -> m -> m
(<>) = mappend

instance Monoid [a] where
  mempty  = []
  mappend = (++)

--  Functions combine pointwise, which is what composes hooks: an
--  xmonad-style composeAll is mconcat over them.
instance Monoid b => Monoid (a -> b) where
  mempty        = \_ -> mempty
  mappend f g   = \x -> f x `mappend` g x

instance Monoid () where
  mempty      = ()
  mappend _ _ = ()

--  The first comparison that is not EQ decides, as when comparing
--  records field by field.
instance Monoid Ordering where
  mempty         = EQ
  mappend LT _   = LT
  mappend EQ y   = y
  mappend GT _   = GT

--  Nothing is the unit; two values combine with their own mappend.
instance Monoid a => Monoid (Maybe a) where
  mempty                    = Nothing
  mappend Nothing m         = m
  mappend m Nothing         = m
  mappend (Just a) (Just b) = Just (a `mappend` b)

instance (Monoid a, Monoid b) => Monoid (a, b) where
  mempty                      = (mempty, mempty)
  mappend (a1, b1) (a2, b2)   = (a1 `mappend` a2, b1 `mappend` b2)

instance (Monoid a, Monoid b, Monoid c) => Monoid (a, b, c) where
  mempty = (mempty, mempty, mempty)
  mappend (a1, b1, c1) (a2, b2, c2) =
    (a1 `mappend` a2, b1 `mappend` b2, c1 `mappend` c2)

--  Functions from a type to itself, under composition.
newtype Endo a = Endo { appEndo :: a -> a }

instance Monoid (Endo a) where
  mempty                    = Endo id
  mappend (Endo f) (Endo g) = Endo (f . g)

--  Bool under (&&).
newtype All = All { getAll :: Bool }
  deriving (Eq, Ord, Show)

instance Monoid All where
  mempty                  = All True
  mappend (All a) (All b) = All (a && b)

--  Bool under (||).
newtype Any = Any { getAny :: Bool }
  deriving (Eq, Ord, Show)

instance Monoid Any where
  mempty                  = Any False
  mappend (Any a) (Any b) = Any (a || b)

--  Numbers under addition.
newtype Sum a = Sum { getSum :: a }
  deriving (Eq, Ord, Show)

instance Num a => Monoid (Sum a) where
  mempty                  = Sum 0
  mappend (Sum a) (Sum b) = Sum (a + b)

--  Numbers under multiplication.
newtype Product a = Product { getProduct :: a }
  deriving (Eq, Ord, Show)

instance Num a => Monoid (Product a) where
  mempty                          = Product 1
  mappend (Product a) (Product b) = Product (a * b)

--  The leftmost Just.
newtype First a = First { getFirst :: Maybe a }
  deriving (Eq, Ord, Show)

instance Monoid (First a) where
  mempty                    = First Nothing
  mappend (First Nothing) y = y
  mappend x _               = x

--  The rightmost Just.
newtype Last a = Last { getLast :: Maybe a }
  deriving (Eq, Ord, Show)

instance Monoid (Last a) where
  mempty                   = Last Nothing
  mappend x (Last Nothing) = x
  mappend _ y              = y
