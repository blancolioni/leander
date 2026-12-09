module test_65_instance_context where

--  An instance context needs no parentheses when it is a single
--  predicate, and an instance may be for a function type (#215).

class Mon a where
  mzero :: a
  (<+>) :: a -> a -> a

instance Mon [b] where
  mzero = []
  xs <+> ys = xs ++ ys

instance Mon b => Mon (Maybe b) where
  mzero = Nothing
  Nothing <+> m = m
  m <+> Nothing = m
  Just a <+> Just b = Just (a <+> b)

instance Mon b => Mon (a -> b) where
  mzero = \_ -> mzero
  f <+> g = \x -> f x <+> g x

--  Without parentheses, "Mon T" is still an instance, not a context.
data T = T

instance Mon T where
  mzero = T
  _ <+> _ = T

icMaybe = Just "ab" <+> Nothing <+> Just "c" == Just "abc"

icFunction = (show <+> (\_ -> "!") <+> mzero) 7 == "7!"
