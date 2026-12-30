module test_77_floating where

--  Floating, RealFloat and Read for Double (#85). Each check holds in both
--  object representations, so a result that is not exact is compared to
--  within what Tagged_32's Doubles can tell apart.

near :: Double -> Double -> Bool
near x y = abs (x - y) <= 2.0e-6 * max 1.0 (abs y)

allNear :: [(Double, Double)] -> Bool
allNear = all (\p -> near (fst p) (snd p))

flExpLog = allNear [ (exp 1, 2.718281828459045), (log 10, 2.302585092994046)
                   , (sqrt 2, 1.4142135623730951), (2 ** 0.5, 1.4142135623730951)
                   , (logBase 2 1024, 10), (log (exp 3), 3), (4 ** negate 1.5, 0.125) ]
           && exp 0 == 1 && log 1 == 0 && sqrt 6.25 == 2.5 && 2 ** 10 == 1024

flTrig = near pi 3.141592653589793
         && allNear [ (sin (pi / 6), 0.5), (cos (pi / 3), 0.5), (tan (pi / 4), 1)
                    , (asin 1, pi / 2), (acos 0.5, pi / 3), (atan 1, pi / 4) ]
         && sin 0 == 0 && cos 0 == 1

flHyperbolic = allNear [ (sinh 1, 1.1752011936438014), (cosh 1, 1.5430806348152437)
                       , (tanh 1, 0.7615941559557649), (asinh 1, 0.881373587019543)
                       , (acosh 2, 1.3169578969248166), (atanh 0.5, 0.5493061443340549) ]

--  Nothing raises: outside a function's domain is a NaN, and past its
--  range an infinity.
flEdges = isNaN (sqrt (negate 1)) && isNaN (log (negate 1)) && isNaN (asin 2)
          && isNaN (acosh 0) && isNaN (sin (1 / 0)) && isNaN (sqrt (0 / 0))
          && log 0 == negate (1 / 0) && exp 1000 == 1 / 0
          && exp (negate 1000) == 0 && atanh 1 == 1 / 0 && 0 ** 0 == 1

flAtan2 = allNear [ (atan2 1 1, pi / 4), (atan2 1 (negate 1), 3 * pi / 4)
                  , (atan2 (negate 1) (negate 1), negate (3 * pi / 4))
                  , (atan2 1 0, pi / 2), (atan2 0 (negate 1), pi)
                  , (atan2 (negate 0.0) (negate 1), negate pi) ]
          && isNegativeZero (atan2 (negate 0.0) 1)

flClassify = isNaN (0 / 0) && not (isNaN 1) && not (isNaN (1 / 0))
             && isInfinite (1 / 0) && isInfinite (negate 1 / 0)
             && not (isInfinite 1.0e30) && not (isInfinite (0 / 0))
             && isNegativeZero (negate 0.0) && not (isNegativeZero 0.0)
             && not (isNegativeZero (negate 1))
             && isDenormalized (scaleFloat (lo - 2) 1.0)
             && not (isDenormalized (scaleFloat (lo - 1) 1.0))
             && not (isDenormalized 0.0)
    where lo = fst (floatRange 1.0)

flParts = exponent 8.0 == 4 && significand 8.0 == 0.5
          && exponent (negate 0.75) == 0 && significand (negate 0.75) == negate 0.75
          && exponent 0.0 == 0 && significand 0.0 == 0
          && scaleFloat 3 1.5 == 12 && scaleFloat (negate 2) 1.0 == 0.25
          && isInfinite (scaleFloat 5000 1.0) && scaleFloat (negate 5000) 1.0 == 0
          && encodeFloat (toInteger 3) 4 == 48.0
          && fromInteger (floatRadix 1.0) == 2
          && all (\x -> scaleFloat (exponent x) (significand x) == x)
                 [1.0, 0.1, negate 37.5, 1.0e-30, 1.0e30]

--  The digits, range and isIEEE describe the machine's word.
flWord = (1.0 + ulp) /= 1.0 && (1.0 + ulp / 4) == 1.0
         && not (isInfinite (scaleFloat (hi - 1) 1.0)) && isInfinite (scaleFloat hi 1.0)
         && isIEEE 1.0 == (floatDigits 1.0 == 53)
    where ulp = scaleFloat (1 - floatDigits 1.0) 1.0
          hi  = snd (floatRange 1.0)

--  The classes' own defaults, at a type that gives only the methods it must.
newtype Wrap = Wrap Double deriving (Eq, Ord)

unwrap :: Wrap -> Double
unwrap (Wrap x) = x

lift :: (Double -> Double) -> Wrap -> Wrap
lift f (Wrap x) = Wrap (f x)

instance Show Wrap where
    show (Wrap x) = show x

instance Num Wrap where
    Wrap x + Wrap y = Wrap (x + y)
    Wrap x - Wrap y = Wrap (x - y)
    Wrap x * Wrap y = Wrap (x * y)
    negate = lift negate
    abs = lift abs
    signum = lift signum
    fromInteger n = Wrap (fromInteger n)

instance Fractional Wrap where
    Wrap x / Wrap y = Wrap (x / y)
    fromRational r = Wrap (fromRational r)

instance Real Wrap where
    toRational (Wrap x) = toRational x

instance RealFrac Wrap where
    properFraction (Wrap x) = case properFraction x of (n, f) -> (n, Wrap f)

instance Floating Wrap where
    pi = Wrap pi
    exp = lift exp
    log = lift log
    sin = lift sin
    cos = lift cos
    asin = lift asin
    acos = lift acos
    atan = lift atan
    sinh = lift sinh
    cosh = lift cosh
    asinh = lift asinh
    acosh = lift acosh
    atanh = lift atanh

instance RealFloat Wrap where
    floatRadix (Wrap x) = floatRadix x
    floatDigits (Wrap x) = floatDigits x
    floatRange (Wrap x) = floatRange x
    exponent (Wrap x) = exponent x
    scaleFloat n = lift (scaleFloat n)
    isNaN (Wrap x) = isNaN x
    isInfinite (Wrap x) = isInfinite x
    isDenormalized (Wrap x) = isDenormalized x
    isNegativeZero (Wrap x) = isNegativeZero x
    isIEEE (Wrap x) = isIEEE x

flDefaults = allNear [ (unwrap (Wrap 2 ** Wrap 3), 8), (unwrap (sqrt (Wrap 2)), sqrt 2)
                     , (unwrap (logBase (Wrap 2) (Wrap 8)), 3)
                     , (unwrap (tan (Wrap 1)), tan 1), (unwrap (tanh (Wrap 1)), tanh 1) ]
             && significand (Wrap 12) == Wrap 0.75
             && encodeFloat (toInteger 3) 4 == Wrap 48

--  The Report's atan2, against the machine's.
flAtan2Default = and [ same (unwrap (atan2 (Wrap y) (Wrap x))) (atan2 y x) | y <- vs, x <- vs ]
                 && isNaN (atan2 (Wrap (0 / 0)) (Wrap 1))
    where vs = [0.0, negate 0.0, 1.0, negate 1.0, 2.5, negate 2.5]
          same a b = near a b && isNegativeZero a == isNegativeZero b

flRead = (read "1.5" :: Double) == 1.5
         && (read "3" :: Double) == 3
         && (read " -2.5e-1 " :: Double) == negate 0.25
         && (read "(-1.5)" :: Double) == negate 1.5
         && (read "2E3" :: Double) == 2000
         && (read "0.1" :: Double) == 0.1
         && (read "[1.5,2,-3.0]" :: [Double]) == [1.5, 2, negate 3]
         && (read "Just (0.5,2)" :: Maybe (Double, Int)) == Just (0.5, 2)
         && isNaN (read "NaN") && (read "-Infinity" :: Double) == negate (1 / 0)
         && isNegativeZero (read "-0.0")
         && isInfinite (read "1e400") && (read "1e-400" :: Double) == 0
         && isInfinite (read "1e99999999999")

flReads = null (bad "") && null (bad ".5") && null (bad "x") && null (bad "infinity")
          && (reads "1.5 rest" :: [(Double, String)]) == [(1.5, " rest")]
          && (reads "1.x" :: [(Double, String)]) == [(1, ".x")]
    where bad s = reads s :: [(Double, String)]

--  What show writes, read reads back.
flReadShow = all (\x -> read (show x) == x) (xs ++ map negate xs ++ map recip xs)
    where xs = [ fromIntegral n / 7 | n <- [1 .. 40] ] ++ [1.0e30, 1.0e-30, 123456.789]

--  A character whose evaluation reads another Double.
flReadNested = (read ('1' : map (\x -> if x > 1 then '5' else '.') [read "0.5", read "2.5" :: Double]) :: Double)
               == 1.5
