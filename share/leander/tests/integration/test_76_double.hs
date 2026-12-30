module test_76_double where

--  Floating literals and Double's Prelude instances (#85). Each check
--  holds in both object representations: where Tagged_32's Doubles would
--  round, it uses fractions that they hold exactly.

import Data.Ratio

doLiterals = 1.5 + 2.25 == 3.75
             && 2e3 == 2000.0
             && 2.5E-1 == 0.25
             && show 3.7 == "3.7"
             && show 0.1 == "0.1"
             && show 1.0e-2 == "1.0e-2"
             && show 6.02e23 == "6.02e23"

--  Past the range of a Double in either word.
doLiteralRange = show 1e400 == "Infinity" && show 1e-400 == "0.0"

--  An integer literal is a Double where one is wanted.
doIntegerLiteral = 3.5 * 2 == 7 && (1 :: Double) / 4 == 0.25

doPattern :: Double -> Int
doPattern 0     = 0
doPattern 1.5   = 1
doPattern (-2.5) = 2
doPattern x     = 3

doFloatPattern :: Double -> String
doFloatPattern 0.5 = "half"
doFloatPattern 0.1 = "tenth"
doFloatPattern _   = "other"

doPatterns = map doPattern [0, 1.5, negate 2.5, 2.5, negate 0.0] == [0, 1, 2, 3, 0]
             && map doFloatPattern [0.5, 0.1, 0] == ["half", "tenth", "other"]
             && (case 2.5 of { 2.5 -> True; _ -> False })

doNested :: Maybe Double -> Int
doNested (Just 0.5) = 1
doNested (Just _)   = 2
doNested Nothing    = 3

doNestedPatterns = map doNested [Just 0.5, Just 1, Nothing] == [1, 2, 3]

doOrd = 1.5 < 2.5 && not (2.5 < 2.5) && 2.5 <= 2.5 && 2.5 > 1.5 && 2.5 >= 2.5
        && compare 1.5 2.5 == LT && compare 2.5 2.5 == EQ && compare 2.5 1.5 == GT
        && max 1.5 2.5 == 2.5 && min 1.5 2.5 == 1.5
        && maximum [1.5, 3.25, 2.0] == 3.25

--  Every ordering against a NaN is False, and only (/=) is True.
doNaN = let n = 0 / 0 :: Double
        in not (n == n) && n /= n
           && not (or [n < 1, n <= 1, n > 1, n >= 1, 1 < n, 1 <= n, 1 > n, 1 >= n])
           && show n == "NaN" && show (abs n) == "NaN" && show (signum n) == "NaN"

doNum = abs (negate 1.5) == 1.5 && abs 1.5 == 1.5
        && signum (negate 2.5) == negate 1 && signum 2.5 == 1 && signum 0.0 == 0.0
        && show (abs (negate 0.0)) == "0.0" && show (negate 0.0) == "-0.0"
        && 1.5 - 2.0 == negate 0.5
        && sum [0.5, 0.25, 0.125] == 0.875 && product [1.5, 2, 4] == 12
        && 1.5 ^ 3 == 3.375 && 2.0 ^^ negate 2 == 0.25
        && fromIntegral (7 :: Int) / 2 == 3.5

doFractional = 1 / 0.0 > 1.0e30 && recip 4.0 == 0.25
               && fromRational (3 % 8) == 0.375

doShow = show (Just (negate 1.5)) == "Just (-1.5)"
         && show (Just 1.5) == "Just 1.5"
         && show [1.0, 2.5] == "[1.0,2.5]"
         && show (Just (negate 0.0)) == "Just (-0.0)"
         && show (negate 1.5, 2.0) == "(-1.5,2.0)"

doRealFrac = map truncate xs == [2, negate 2, 2, 3, negate 3]
             && map round xs == [2, negate 2, 3, 4, negate 4]
             && map ceiling xs == [3, negate 2, 3, 4, negate 3]
             && map floor xs == [2, negate 3, 2, 3, negate 4]
             && properFraction (negate 3.75) == (negate 3, negate 0.75)
             && round 0.5 == 0 && round 1.5 == 2 && round (negate 0.5) == 0
    where xs = [2.5, negate 2.5, 2.75, 3.5, negate 3.5]

--  The fraction is right even where the whole part does not fit an Int.
doBigFraction = snd (properFraction 1048576.5) == 0.5
                && snd (properFraction 1.0e30) == 0.0
                && show (snd (properFraction (1 / 0.0))) == "NaN"
                && truncate (1 / 0.0) == 0

doRational = toRational 0.375 == 3 % 8
             && toRational (negate 2.5) == negate (5 % 2)
             && toRational 0.1 == 1 % 10
             && toRational 0.0 == 0
             && toRational 1000000.0 == 1000000
             && toRational 1.0e-30 == 0
             && (realToFrac 2.5 :: Double) == 2.5
             && (realToFrac (3 :: Int) :: Double) == 3
             && fromRational (toRational 0.7) == 0.7

--  What toRational gives is always x again, or as near as an Int allows.
doRationalMany = all (\n -> let x = fromIntegral n / 97 :: Double
                            in fromRational (toRational x) == x) [1 .. 300]

doEnum = [1.0 .. 4.0] == [1, 2, 3, 4]
         && [1.5 .. 4.0] == [1.5, 2.5, 3.5, 4.5]
         && [1.0, 1.5 .. 3.0] == [1, 1.5, 2, 2.5, 3]
         && [3.0, 2.0 .. 1.0] == [3, 2, 1]
         && length [0.0, 0.1 .. 1.0] == 11
         && take 3 [0.5 ..] == [0.5, 1.5, 2.5]
         && take 3 [0.5, 1.0 ..] == [0.5, 1.0, 1.5]
         && succ 1.5 == 2.5 && pred 1.5 == 0.5
         && fromEnum 2.75 == 2 && toEnum 3 == 3.0

doMean :: [Double] -> Double
doMean xs = sum xs / fromIntegral (length xs)

doProgram = doMean [1, 2, 3.5, 5.5] == 3.0

main :: IO ()
main = do
    print 3.7
    print (3.7 + 1)
    print (map (/ 4) [1.0, 2, 3])
