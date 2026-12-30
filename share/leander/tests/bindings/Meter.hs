-- A fixed program whose exports pass Doubles (#85): as arguments and
-- results, in lists, and in tuples.
module Meter where

type Reading = (String, Double)

scale :: Double -> Double -> Double
scale factor x = factor * x

mean :: [Double] -> Double
mean xs = sum xs / fromIntegral (length xs)

running :: [Double] -> [Double]
running = tail . scanl (+) 0

split :: Double -> (Int, Double)
split = properFraction

above :: Double -> [Reading] -> [Reading]
above limit readings = [ (name, x) | (name, x) <- readings, x > limit ]

foreign export skit "scale" scale :: Double -> Double -> Double
foreign export skit "mean" mean :: [Double] -> Double
foreign export skit "running" running :: [Double] -> [Double]
foreign export skit "split" split :: Double -> (Int, Double)
foreign export skit "above" above :: Double -> [Reading] -> [Reading]
