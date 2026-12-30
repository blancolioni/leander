module test_70_ratio where

import Data.Ratio

--  Rational, Data.Ratio and the numeric classes below Num (#192).

--  A ratio is kept in lowest terms, with a positive denominator.
raLowest = numerator r == 1 && denominator r == 2
           && numerator s == negate 3 && denominator s == 2
  where r = 3 % 6 :: Rational
        s = 6 % negate 4 :: Rational

--  Arithmetic, as in xmonad's Tall: a master ratio of 1/2, stepped by
--  3/100.
raArithmetic = half + step == 53 % 100
               && half - step == 47 % 100
               && half * 3 == 3 % 2
               && half / step == 50 % 3
               && recip step == 100 % 3
               && negate half + 1 == half
  where half = 1 % 2 :: Rational
        step = 3 % 100

--  Comparison crosses the denominators.
raOrd = compare (1 % 3) (1 % 2 :: Rational) == LT
        && 2 % 4 == (1 % 2 :: Rational)
        && max (2 % 3) (3 % 4 :: Rational) == 3 % 4

--  Back to whole numbers: a pixel count from a fraction of the screen.
raRounding = floor (7 % 2 :: Rational) == (3 :: Int)
             && floor (negate 7 % 2 :: Rational) == (negate 4 :: Int)
             && ceiling (1 % 2 :: Rational) == (1 :: Int)
             && truncate (negate 7 % 2 :: Rational) == (negate 3 :: Int)
             && round (5 % 2 :: Rational) == (2 :: Int)
             && round (7 % 2 :: Rational) == (4 :: Int)
             && round (negate 5 % 2 :: Rational) == (negate 2 :: Int)
             && round (1024 * (3 % 10) :: Rational) == (307 :: Int)

--  Shown as the Report shows it.
raShow = show (3 % 4 :: Rational) == "3 % 4"
         && show (negate 3 % 4 :: Rational) == "(-3) % 4"
         && show (Just (1 % 2 :: Rational)) == "Just (1 % 2)"

--  The Integral, Real and Fractional functions.
raFunctions = gcd 12 18 == 6 && lcm 4 6 == 12 && lcm 0 3 == 0
              && even 4 && odd 7 && div (negate 7) 2 == negate 4
              && mod (negate 7) 2 == 1 && quotRem (negate 7) 2 == (negate 3, negate 1)
              && fromInteger (toInteger 5) == (5 :: Int)
              && (2 % 3 :: Rational) ^ 3 == 8 % 27
              && (2 % 3 :: Rational) ^^ negate 2 == 9 % 4
              && realToFrac (3 :: Int) == (3 :: Rational)
              && fromIntegral (7 :: Int) / 2 == (7 % 2 :: Rational)
              && toRational (5 :: Int) == 5

--  A Fractional type defaults to Double (#85), and Int is still preferred.
raDefault = show (1 / 2 + 1) == "1.5" && show (2 * 3) == "6"

raApprox = approxRational (1 % 3 :: Rational) (1 % 100) == 1 % 3
           && approxRational (355 % 113 :: Rational) (1 % 100) == 22 % 7
