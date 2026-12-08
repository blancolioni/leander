module test_60_qualified_prelude where

--  The Prelude imported only qualified, with its classes and a few names
--  besides (#222).  What the compiler generates -- do, comprehensions,
--  arithmetic sequences, if, guards, deriving, and the driver's runIO --
--  still means the Prelude's names.

import qualified Prelude as P
import Prelude (IO, Eq, Ord, Show, Read, Enum, Bounded, Maybe(..), Int)

data QpColour = QpRed | QpGreen | QpBlue
  deriving (Eq, Ord, Show, Read, Enum, Bounded)

data QpBox = QpBox Int QpColour
  deriving (Eq, Ord, Show)

qpSign :: Int -> Int
qpSign n
  | (P.<) n 0 = 0
  | (P.==) n 0 = 1
  | P.otherwise = 2

qpHalf :: Int -> Maybe Int
qpHalf n = if (P.==) (P.mod n 2) 0 then Just (P.div n 2) else Nothing

qpQuarter :: Int -> Maybe Int
qpQuarter n = do
  h <- qpHalf n
  qpHalf h

qpZero :: Int -> P.Bool
qpZero 0 = P.True
qpZero _ = P.False

qpAll :: [QpColour]
qpAll = [P.minBound .. P.maxBound]

qpGreen :: QpColour
qpGreen = P.read "QpGreen"

--  The types the machine provides, and the String synonym, named behind
--  the Prelude's qualifier (#224).
qpLength :: [P.Char] -> P.Int
qpLength = P.length

qpTwice :: P.String -> P.String
qpTwice s = (P.++) s s

qpSameInteger :: P.Integer -> P.Integer
qpSameInteger x = x

qpSameDouble :: P.Double -> P.Double
qpSameDouble x = x

main :: IO ()
main = do
  P.print [(P.*) x 2 | x <- [1 .. 3], P.odd x]
  P.print [QpRed ..]
  P.print (qpQuarter 12, qpQuarter 6)
  P.print (P.map qpSign [P.negate 1, 0, 5])
  P.print ((P.<) QpRed QpBlue, (P.==) (QpBox 1 QpGreen) (QpBox 1 QpGreen))
  P.print (QpBox 2 QpBlue, qpAll)
  P.print (qpGreen, qpZero 0, qpZero 3)
  P.print (qpLength "abc", qpTwice "ab")
