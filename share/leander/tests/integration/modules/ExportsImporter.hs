module ExportsImporter where
-- A module's exports include those of the modules it imports, however it
-- imports them.

import qualified Exports as E ()

double :: Int -> Int
double n = n * 2

foreign export skit "double" double :: Int -> Int
