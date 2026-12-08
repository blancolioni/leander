module test_59_standard_modules where

--  The installed library modules (#213).  This file sits outside the
--  modules fixture directory, so Data.List here is the installed one.
--  Each value is a check, True when the function behaves.

import Data.Maybe
import Control.Monad
import Data.List
import qualified Data.Char as C

stdFromMaybe = fromMaybe 0 Nothing + fromMaybe 0 (Just 7) == 7

stdFromJust = fromJust (Just 3) == 3

stdIsJust = isJust (Just 'x') && isNothing (listToMaybe [])
            && not (isJust (listToMaybe [])) && not (isNothing (Just 1))

stdCatMaybes = catMaybes [Just 1, Nothing, Just 2, Nothing, Just 4] == [1, 2, 4]

stdMapMaybe = mapMaybe (\x -> if x > 2 then Just (x * 10) else Nothing)
                       [1, 2, 3, 4]
              == [30, 40]

stdListToMaybe = listToMaybe [5, 6] == Just 5 && isNothing (listToMaybe [])

stdMaybeToList = maybeToList (Just 'a') == "a"
                 && null (maybeToList (find (> 9) [1]))

--  Control.Monad, in the list and Maybe monads, and in IO.
stdWhen = when True Nothing == Nothing && when False Nothing == Just ()
          && unless False Nothing == Nothing && unless True Nothing == Just ()

stdForM = forM [1, 2] (\x -> [x, x * 10]) == [[1, 2], [1, 20], [10, 2], [10, 20]]

stdFoldM = foldM (\acc x -> if x > 0 then Just (acc + x) else Nothing) 0 [1, 2, 3]
           == Just 6

stdFoldMFails = isNothing (foldM (\acc x -> if x > 0 then Just (acc + x) else Nothing)
                                 0 [1, 0, 3])

stdReplicateM = replicateM 2 "ab" == ["aa", "ab", "ba", "bb"]

stdZipWithM = zipWithM (\a b -> Just (a * b)) [1, 2, 3] [4, 5, 6] == Just [4, 10, 18]

stdLiftM = liftM (+ 1) (Just 4) == Just 5

stdLiftM2 = liftM2 (+) [1, 2] [10, 20] == [11, 21, 12, 22]

main :: IO ()
main = do
  forM_ [1, 2] (\x -> when (x > 1) (putStr ""))
  replicateM_ 2 (putStr "")
  foldM_ (\a x -> return (a + x)) 0 [1, 2, 3]
  zipWithM_ (\a b -> putStr "") [1] [2]
  unless False (return ())

--  Data.List
stdSort = sort [3, 1, 2, 5, 4] == [1, 2, 3, 4, 5] && null (sort (tail [1]))

stdSortBy = map snd (sortBy (\a b -> compare (fst a) (fst b))
                            [(2, 'a'), (1, 'b'), (2, 'c'), (1, 'd')])
            == "bdac"

stdInsert = insert 3 [1, 2, 4, 5] == [1, 2, 3, 4, 5] && insert 9 [] == [9]

stdNub = nub [1, 2, 1, 3, 2, 4] == [1, 2, 3, 4]

stdDelete = delete 2 [1, 2, 3, 2] == [1, 3, 2] && delete 7 [1] == [1]

stdDifference = [1, 2, 3, 4, 3] \\ [3, 1] == [2, 4, 3]

stdFind = find (> 2) [1, 2, 3, 4] == Just 3 && isNothing (find (> 9) [1, 2, 3])

stdPartition = partition even [1, 2, 3, 4, 5] == ([2, 4], [1, 3, 5])

stdIntercalate = intercalate ", " ["a", "b", "c"] == "a, b, c"
                 && intercalate ", " [] == ""

stdPrefix = isPrefixOf "ab" "abc" && isSuffixOf "bc" "abc"
            && not (isPrefixOf "b" "abc") && not (isSuffixOf "ab" "abc")

--  Data.Char, imported qualified
stdCase = map C.toUpper "Hello, World 1" == "HELLO, WORLD 1"
          && map C.toLower "Hello, World 1" == "hello, world 1"

stdOrdChr = C.ord 'A' == 65 && C.chr 98 == 'b'

stdClasses = filter C.isDigit "a1b2" == "12" && filter C.isAlpha "a1b2" == "ab"
             && filter C.isSpace "a b\tc" == " \t"
             && filter C.isUpper "aBcD" == "BD"
             && filter C.isLower "aBcD" == "ac"
             && filter C.isAlphaNum "a-1" == "a1"
