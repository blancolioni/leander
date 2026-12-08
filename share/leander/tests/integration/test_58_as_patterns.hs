module test_58_as_patterns where

--  As-patterns (Haskell 2010, section 3.17; #186).

data AsStack a = AsStack a [a] [a]

asTop :: AsStack a -> a
asTop (AsStack t _ _) = t

--  The shape of xmonad's focusUp'.
asFocusUp :: AsStack a -> AsStack a
asFocusUp s@(AsStack t (l:ls) rs) = AsStack l ls (t:rs)
asFocusUp s = s

asFocused = asTop (asFocusUp (AsStack 1 [2, 3] []))

asUnchanged = asTop (asFocusUp (AsStack 5 [] []))

asDup :: [Int] -> [Int]
asDup xs@(x:_) = x : xs
asDup [] = []

asDupLength = length (asDup [1, 2, 3])

asNested :: Maybe (Int, Int) -> Int
asNested (Just p@(a, b)) = fst p + a + b
asNested Nothing = 0

asNestedValue = asNested (Just (1, 2))

asCase = case [3, 4] of { whole@(x:_) -> x + length whole; [] -> 0 }

asLambda = (\p@(a, _) -> a + snd p) (3, 4)

asVariable = (\a@b -> a + b) 4

asGuard :: [Int] -> Int
asGuard xs@(x:_) | x > 1 = length xs
asGuard _ = 0

asGuarded = asGuard [2, 5, 9] + asGuard [0, 1]

asLet = let w@(h:_) = [6, 7] in h + length w

asWhole@(asFirst:_) = [10, 20, 30]

asBound = asFirst + length asWhole

asComprehension = sum [length w | w@(_:_) <- [[1], [], [2, 3]]]

asFromJust :: Maybe Int -> Int
asFromJust (Just x) = x
asFromJust Nothing = 0

asTwiceF :: Maybe Int -> Int
asTwiceF a@b@(Just n) = n + asFromJust a + asFromJust b
asTwiceF _ = 0

asTwice = asTwiceF (Just 3)
