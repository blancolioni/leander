module test_73_int_wrap where

--  Int arithmetic wraps at the width's limit, as two's complement does,
--  whichever object representation Skit was built with: 30 bits in
--  Tagged_32, 32 in NaN_Boxed_64 (#258). Each check holds in both.

iwAdd = maxBound + 1 == (minBound :: Int)
        && minBound + negate 1 == (maxBound :: Int)

iwSub = minBound - 1 == (maxBound :: Int)
        && maxBound - negate 1 == (minBound :: Int)

iwNegate = negate minBound == (minBound :: Int)
           && negate maxBound == (minBound + 1 :: Int)

--  (2^(w-1) - 1)^2 is 1 modulo 2^w, and (2^(w-1))^2 is 0.
iwMul = maxBound * maxBound == (1 :: Int)
        && minBound * minBound == (0 :: Int)
        && maxBound * 2 == (negate 2 :: Int)
        && minBound * negate 1 == (minBound :: Int)

iwDiv = minBound `quot` negate 1 == (minBound :: Int)
        && minBound `div` negate 1 == (minBound :: Int)
        && minBound `rem` negate 1 == (0 :: Int)
        && minBound `mod` negate 1 == (0 :: Int)

--  A value that wrapped still compares and computes as an Int.
iwRoundTrip = (maxBound + 1) - 1 == (maxBound :: Int)
              && (minBound :: Int) < maxBound
