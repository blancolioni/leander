-- No kinds: a tuple synonym only helps, and there is no export.
module NoKinds where

type Point = (Int, Int)

origin :: Point
origin = (0, 0)
