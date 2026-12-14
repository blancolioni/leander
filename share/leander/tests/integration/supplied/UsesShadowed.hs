-- A file module whose import a supplied source can replace (#280).
module UsesShadowed where

import Shadowed

viaShadowed :: Int
viaShadowed = shadowed
