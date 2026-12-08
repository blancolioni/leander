module OwnPreludeNames where
-- Declares names the Prelude declares too, and reaches the Prelude's
-- with a qualifier (#166).  The Prelude's own code keeps the Prelude's:
-- words still splits on the Prelude's isSpace.

lookup :: Int -> [(Int, b)] -> Maybe b
lookup k xs = Prelude.lookup (k + 1) xs

isSpace :: Char -> Bool
isSpace c = c == 'x'

(++) :: Int -> Int -> Int
a ++ b = a - b

ownLookup :: Bool
ownLookup = lookup 1 [(1, 'a'), (2, 'b')] == Just 'b'

ownPrelude :: Bool
ownPrelude = Prelude.lookup 1 [(1, 'a')] == Just 'a'

ownIsSpace :: Bool
ownIsSpace = isSpace 'x' && not (isSpace ' ')

ownWords :: Bool
ownWords = words "axb c" == ["axb", "c"]

ownOperator :: Bool
ownOperator = 10 ++ 3 == 7 && (Prelude.++) "ab" "c" == "abc"
