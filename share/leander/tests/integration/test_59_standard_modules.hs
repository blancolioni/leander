module test_59_standard_modules where

--  The installed library modules (#213).  This file sits outside the
--  modules fixture directory, so Data.List here is the installed one.
--  Each value is a check, True when the function behaves.

import Data.Maybe
import Control.Monad
import Data.List
import qualified Data.Char as C
import qualified Data.Map as M
import Data.Monoid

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

--  Data.Map, imported qualified (#216).
abc :: M.Map Int String
abc = M.fromList [(3, "c"), (1, "a"), (2, "b")]

--  Enough keys, inserted in order and deleted again, to rotate the tree
--  every way.
upTo :: Int -> M.Map Int Int
upTo n = M.fromList [(k, k * k) | k <- [1 .. n]]

stdMapBuild = M.toList abc == [(1, "a"), (2, "b"), (3, "c")]
              && M.size abc == 3 && M.null M.empty && not (M.null abc)
              && M.toList (M.singleton 'x' True) == [('x', True)]
              && M.keys abc == [1, 2, 3] && M.elems abc == ["a", "b", "c"]

stdMapLookup = M.lookup 2 abc == Just "b" && M.lookup 9 abc == Nothing
               && M.member 1 abc && not (M.member 0 abc)
               && M.findWithDefault "?" 9 abc == "?"
               && abc M.! 3 == "c" && (M.!) abc 1 == "a"

stdMapUpdate =
  M.toList (M.insert 2 "B" abc) == [(1, "a"), (2, "B"), (3, "c")]
  && M.toList (M.insertWith (++) 2 "x" abc) == [(1, "a"), (2, "xb"), (3, "c")]
  && M.toList (M.delete 2 abc) == [(1, "a"), (3, "c")]
  && M.delete 9 abc == abc
  && M.toList (M.adjust (++ "!") 1 abc) == [(1, "a!"), (2, "b"), (3, "c")]
  && M.toList (M.alter (const Nothing) 3 abc) == [(1, "a"), (2, "b")]
  && M.toList (M.alter (const (Just "d")) 4 abc)
       == [(1, "a"), (2, "b"), (3, "c"), (4, "d")]
  && M.toList (M.alter (fmap (++ "?")) 2 abc) == [(1, "a"), (2, "b?"), (3, "c")]

stdMapBalance =
  M.keys (upTo 200) == [1 .. 200] && M.size (upTo 200) == 200
  && M.keys (foldr M.delete (upTo 200) [2, 4 .. 200]) == [1, 3 .. 199]
  && M.keys (M.fromList [(k, ()) | k <- [200, 199 .. 1]]) == [1 .. 200]
  && M.lookup 150 (upTo 200) == Just 22500

stdMapTraverse =
  M.elems (M.map length abc) == [1, 1, 1]
  && M.elems (fmap (++ "!") abc) == ["a!", "b!", "c!"]
  && M.keys (M.filter even (upTo 10)) == [2, 4, 6, 8, 10]
  && M.foldr (+) 0 (upTo 4) == 30
  && M.foldrWithKey (\k _ ks -> k : ks) [] abc == [1, 2, 3]

stdMapUnion =
  M.toList (M.union abc (M.fromList [(3, "z"), (4, "d")]))
    == [(1, "a"), (2, "b"), (3, "c"), (4, "d")]
  && M.toList (M.unionWith (++) abc (M.fromList [(3, "z")]))
    == [(1, "a"), (2, "b"), (3, "cz")]

stdMapInstances =
  abc == M.fromList [(1, "a"), (2, "b"), (3, "c")]
  && abc /= M.insert 4 "d" abc
  && show abc == "fromList [(1,\"a\"),(2,\"b\"),(3,\"c\")]"
  && show (Just (M.singleton 1 'x')) == "Just (fromList [(1,'x')])"

--  Data.Monoid (#215).

stdMonoidBasics =
  mconcat ["ab", "c", ""] == "abc"
  && [1, 2] <> [3] == [1, 2, 3]
  && mconcat [(), ()] == ()
  && (compare 1 1 <> compare 2 3) == LT
  && (compare 1 2 <> compare 3 2) == LT
  && mempty == EQ

stdMonoidMaybeTuples =
  Just [1] <> Nothing <> Just [2] == Just [1, 2]
  && noInts <> noInts == noInts
  && ("a", [True]) <> ("b", [False]) == ("ab", [True, False])
  && ("a", "b", "c") <> ("d", "e", "f") == ("ad", "be", "cf")

noInts :: Maybe [Int]
noInts = Nothing

emptyShow :: Int -> String
emptyShow = mempty

--  Functions combine pointwise: hooks composed the way xmonad's
--  composeAll does.
stdMonoidFunctions =
  mconcat [show, \_ -> "-", show . (* 2)] 21 == "21-42"
  && emptyShow 3 == ""

stdMonoidNewtypes =
  appEndo (Endo (+ 1) <> Endo (* 2)) 5 == 11
  && appEndo mempty 'x' == 'x'
  && getAll (mconcat (map (All . even) [2, 4]))
  && not (getAll (All True <> All False))
  && not (getAny (mconcat (map (Any . odd) [2, 4])))
  && getAny (Any False <> Any True)
  && getSum (mconcat (map Sum [1 .. 10])) == 55
  && getProduct (mconcat (map Product [1 .. 5])) == 120
  && getFirst (First Nothing <> First (Just 1) <> First (Just 2)) == Just 1
  && getLast (Last (Just 1) <> Last (Just 2) <> Last Nothing) == Just 2
  && show (Sum 3) == "Sum {getSum = 3}"
