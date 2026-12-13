-- A script for TrellisHost: its exports name their types by the
-- specification, so they are checked against it as they compile.
module Script where

import TrellisHost

tall :: Layout
tall x y width height count
  | count == 0 = []
  | count == 1 = [(1, x, y, width, height)]
  | otherwise  =
      (1, x, y, half, height)
        : [ (i, x + half, y + (i - 2) * each, width - half, each)
          | i <- [2 .. count] ]
  where
    half = width `quot` 2
    each = height `quot` (count - 1)

full :: Layout
full x y width height count = [ (i, x, y, width, height) | i <- [1 .. count] ]

keys :: OnKey
keys _ _ = return ()

describe :: Describe
describe name n = (name ++ "!", n > 0, if n > 0 then '+' else '-')

total :: Total
total = sum

labels :: Labels
labels n = [ "w" ++ show i | i <- [1 .. n] ]

shift :: Shift
shift places d = [ (i, x + d, y, w, h) | (i, x, y, w, h) <- places ]

start :: Start
start = return ()

foreign export skit "tall" tall :: Layout
foreign export skit "full" full :: Layout
foreign export skit "keys" keys :: OnKey
foreign export skit "describe" describe :: Describe
foreign export skit "total" total :: Total
foreign export skit "labels" labels :: Labels
foreign export skit "shift" shift :: Shift
foreign export skit "start" start :: Start
