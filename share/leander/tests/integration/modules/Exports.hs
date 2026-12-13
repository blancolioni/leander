module Exports (full) where
-- Foreign exports (ADR 0004, #278): each is checked against its type and
-- recorded, whatever the module's export list says.

import HostSpec

foreign export skit "full" full :: Layout
foreign export skit "keys" onKey :: OnKey
foreign export skit "greeting" greeting :: String
foreign export skit "swap" swapPair :: (Int, Bool) -> (Bool, Int)
foreign export skit "count" length :: [Bool] -> Int
foreign export skit "member" elem :: Int -> [Int] -> Bool
foreign export skit "unit" unit :: ()
foreign export skit "later" twice :: Later

full :: Layout
full x y w h count = if count == 0 then [] else [(1, x, y, w, h)]

onKey :: Int -> Int -> IO ()
onKey key modifiers = return ()

greeting :: String
greeting = "hello"

swapPair (a, b) = (b, a)

unit = ()

-- Declared after the export that uses it.
type Later = Char -> [Char]

twice c = [c, c]
