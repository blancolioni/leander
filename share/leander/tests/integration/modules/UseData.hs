module UseData where
-- Imports a module whose name is dotted, so it is found at Data/Tally.hs
-- relative to this file's own directory.
import Data.Tally

doubled :: Int
doubled = tally 21
