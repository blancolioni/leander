module test_78_default where

import Data.Ratio

--  A default declaration (Haskell 2010, section 4.3.4), with a synonym
--  that is declared after it. The first type with every instance needed is
--  chosen: Exact where Int will not do, and Double where that will not.
default (Int, Exact, Double)

type Exact = Ratio Int

dfFractional = show (1 / 2 + 1) == "3 % 2"
dfIntegral = show (2 * 3) == "6"
dfFloating = show (sqrt 6.25) == "2.5"

--  In an instance's methods and a class's defaults too.
data Half = Half

instance Show Half where
    show _ = show (1 / 2)

class Halved a where
    halved :: a -> String
    halved _ = show (3 / 2)

instance Halved Half

dfMethods = show Half == "1 % 2" && halved Half == "3 % 2"
