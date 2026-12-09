module test_68_case_where where

--  A where on a case alternative (Haskell 2010, section 3.13; #187).

--  It sees the alternative's pattern variables.
cwPattern = describe (Just 4) == "big 8" && describe Nothing == "none"
  where
    describe m = case m of
      Just n -> "big " ++ show doubled
        where doubled = n * 2
      Nothing -> "none"

--  It scopes over the guards, and a failed guard falls through to the
--  next alternative.
classify n = case n of
  k | small     -> "small"
    | medium    -> "medium"
    where small  = k < 10
          medium = k < 100
  _ -> "large"

cwGuards = classify 3 == "small" && classify 50 == "medium"
           && classify 500 == "large"

--  Each alternative has its own where, and the names may repeat.
cwSeveral = map pick [1, 2, 3] == [10, 20, 0]
  where
    pick x = case x of
      1 -> v
        where v = 10
      2 -> v
        where v = 20
      _ -> 0

--  A where on one line, after the alternative.
cwOneLine = (case 5 of { n -> m where m = n + 1 }) == 6

--  The function's own where still belongs to the function when it is
--  to the left of the alternatives.
cwOuter x = case x of
    0 -> zero
    _ -> other
  where
    zero  = "zero"
    other = "other"

cwFunction = cwOuter 0 == "zero" && cwOuter 1 == "other"

--  Both: the alternative's where can use the function's.
cwNested x = case x of
    n -> twice
      where twice = base * n * 2
  where
    base = 10

cwBoth = cwNested 3 == 60
