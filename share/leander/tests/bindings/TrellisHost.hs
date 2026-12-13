-- A binding specification, as a host such as trellis would install it
-- for its scripts to import (ADR 0004, section 5).
module TrellisHost where

type Place    = (Int, Int, Int, Int, Int)
type Layout   = Int -> Int -> Int -> Int -> Int -> [Place]
type OnKey    = Int -> Int -> IO ()
type Describe = String -> Int -> (String, Bool, Char)
type Total    = [Int] -> Int
type Labels   = Int -> [String]
type Shift    = [Place] -> Int -> [Place]
type Start    = IO ()
