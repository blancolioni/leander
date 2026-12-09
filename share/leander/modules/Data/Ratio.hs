module Data.Ratio
  ( Ratio, Rational, (%), numerator, denominator, approxRational
  ) where

--  The Ratio library of the Haskell 2010 report, chapter 24.  Until
--  Integer is arbitrary precision (#86), Rational is a Ratio Int.  The
--  Prelude holds the type and its instances, as the classes need it.

infixl 7 %

--  x % y in lowest terms, with a positive denominator.
(%) :: Integral a => a -> a -> Ratio a
x % y = MkRatio x 1 / MkRatio y 1

numerator :: Integral a => Ratio a -> a
numerator (MkRatio x _) = x

denominator :: Integral a => Ratio a -> a
denominator (MkRatio _ y) = y

--  The simplest rational within eps of x: the one with the smallest
--  denominator, as in the report.
approxRational :: RealFrac a => a -> a -> Rational
approxRational rat eps = simplest (toRational (rat - eps))
                                  (toRational (rat + eps))

simplest :: Rational -> Rational -> Rational
simplest x y
  | y < x     = simplest y x
  | x == y    = x
  | x > 0     = simplest' (numerator x) (denominator x)
                          (numerator y) (denominator y)
  | y < 0     = negate (simplest' (negate (numerator y)) (denominator y)
                                  (negate (numerator x)) (denominator x))
  | otherwise = 0

simplest' :: Int -> Int -> Int -> Int -> Rational
simplest' n d n' d'
  | r == 0    = MkRatio q 1
  | q /= q'   = MkRatio (q + 1) 1
  | otherwise = MkRatio (q * n'' + d'') n''
  where q   = quot n d
        r   = rem n d
        q'  = quot n' d'
        r'  = rem n' d'
        s   = simplest' d' r' d r
        n'' = numerator s
        d'' = denominator s
