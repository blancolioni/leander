module test_75_doubles where

--  The machine's Double primitives (#85), imported directly rather than
--  through the Prelude's instances, which test_76_double checks. Every
--  Double here is made from Ints, so it tests no literals. Each check holds in
--  both object representations; the ones that depend on the width are in
--  Leander.Tests.Doubles.

foreign import skit "#doubleAdd" #dbAdd :: Double -> Double -> Double
foreign import skit "#doubleSub" #dbSub :: Double -> Double -> Double
foreign import skit "#doubleMul" #dbMul :: Double -> Double -> Double
foreign import skit "#doubleDiv" #dbDiv :: Double -> Double -> Double
foreign import skit "#doubleNegate" #dbNeg :: Double -> Double
foreign import skit "#doubleEq" #dbEq :: Double -> Double -> Bool
foreign import skit "#doubleLe" #dbLe :: Double -> Double -> Bool
foreign import skit "#intToDouble" #dbFromInt :: Int -> Double
foreign import skit "#doubleToInt" #dbToInt :: Double -> Int
foreign import skit "#doubleShow" #dbShow :: Double -> String

--  dbOver n d is n / d.
dbOver :: Int -> Int -> Double
dbOver n d = #dbDiv (#dbFromInt n) (#dbFromInt d)

dbInf, dbNegInf, dbNaN, dbZero, dbNegZero :: Double
dbInf = dbOver 1 0
dbNegInf = dbOver (negate 1) 0
dbNaN = dbOver 0 0
dbZero = #dbFromInt 0
dbNegZero = #dbNeg dbZero

dbArith = #dbEq (#dbAdd (dbOver 1 2) (dbOver 1 4)) (dbOver 3 4)
          && #dbEq (#dbSub (dbOver 1 2) (dbOver 3 4)) (dbOver (negate 1) 4)
          && #dbEq (#dbMul (dbOver 3 2) (dbOver 5 2)) (dbOver 15 4)
          && #dbEq (#dbDiv (dbOver 3 2) (dbOver 1 4)) (#dbFromInt 6)
          && #dbEq (#dbNeg (dbOver 1 2)) (dbOver (negate 1) 2)

dbCompare = #dbLe (dbOver 1 4) (dbOver 1 2)
            && #dbLe (dbOver 1 2) (dbOver 1 2)
            && not (#dbLe (dbOver 1 2) (dbOver 1 4))
            && #dbLe (dbOver (negate 1) 2) (dbOver 1 4)
            && not (#dbEq (dbOver 1 2) (dbOver 1 4))

--  Zeros are equal whatever their signs, but 1 / -0.0 is -Infinity.
dbZeros = #dbEq dbZero dbNegZero
          && #dbEq (#dbDiv (#dbFromInt 1) dbNegZero) dbNegInf
          && #dbShow dbNegZero == "-0.0"

dbInfinity = #dbEq dbInf dbInf
             && not (#dbEq dbInf dbNegInf)
             && #dbLe (#dbFromInt maxBound) dbInf
             && #dbLe dbNegInf (#dbFromInt minBound)
             && #dbEq (#dbAdd dbInf (#dbFromInt 1)) dbInf
             && #dbEq (#dbDiv (#dbFromInt 1) dbInf) dbZero

--  A NaN is unequal to itself and unordered.
dbNotANumber = not (#dbEq dbNaN dbNaN)
               && not (#dbLe dbNaN dbNaN)
               && not (#dbLe dbNaN dbInf)
               && not (#dbLe dbNegInf dbNaN)
               && #dbShow (#dbSub dbInf dbInf) == "NaN"
               && #dbShow (#dbMul dbInf dbZero) == "NaN"

dbTruncate = #dbToInt (dbOver 7 2) == 3
             && #dbToInt (dbOver (negate 7) 2) == negate 3
             && #dbToInt (dbOver 1 2) == 0
             && #dbToInt (#dbFromInt minBound) == minBound
             && #dbToInt (#dbNeg (#dbFromInt minBound)) == minBound
             && #dbToInt dbInf == 0
             && #dbToInt dbNegInf == 0
             && #dbToInt dbNaN == 0

dbShow = #dbShow dbZero == "0.0"
         && #dbShow (#dbFromInt 1) == "1.0"
         && #dbShow (dbOver (negate 5) 2) == "-2.5"
         && #dbShow (dbOver 1 10) == "0.1"
         && #dbShow (dbOver 7 10) == "0.7"
         && #dbShow (dbOver 1234567 1) == "1234567.0"

--  An exponent outside 0.1 <= x < 10^7, as the Report's showFloat.
dbShowExponent = #dbShow (dbOver 1 100) == "1.0e-2"
                 && #dbShow (dbOver (negate 1) 80) == "-1.25e-2"
                 && #dbShow (#dbFromInt 10000000) == "1.0e7"
                 && #dbShow (#dbFromInt 12500000) == "1.25e7"

dbShowSpecial = #dbShow dbInf == "Infinity"
                && #dbShow dbNegInf == "-Infinity"
                && #dbShow dbNaN == "NaN"

--  A long list of shown Doubles outlives collections.
dbShowMany = all (\n -> #dbShow (#dbFromInt n) == show n ++ ".0") [1 .. 2000]
