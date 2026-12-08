module test_62_layout where

--  The layout algorithm (Haskell 2010, section 10.3; #191).

--  Nested where blocks.
layNested :: Int
layNested = outer 3
  where
    outer n = inner n + 1
      where inner m = m * 2

--  A do block with a multi-line let, and if/then/else at the column of
--  the statements (section 3.6).
layDo :: Maybe Int
layDo = do
  x <- Just 3
  let y = x + 1
      z = y * 2
  if z > 5
  then Just z
  else Nothing

layDoValue :: Int
layDoValue = maybe 0 id layDo

--  A let expression in a guard.
layGuard :: Int -> Int
layGuard x
  | let y = x * 2 in y > 4 = 1
  | otherwise = 0

layGuards :: Int
layGuards = layGuard 3 + layGuard 1 * 10

--  A list with a comma at the start of each line.
layList :: [Int]
layList =
  [ 1
  , 2
  , 3
  ]

laySum :: Int
laySum = sum layList

--  let and in on one line: the block closes at "in".
layOneLine :: Int
layOneLine = let a = 1; b = 2 in a + b

--  A do block in parentheses, closed by the ")".
layParen :: Int
layParen = maybe 0 id (do x <- Just 4
                          return (x + 1))

--  Explicit braces, which layout leaves alone, inside a layout block.
layBraces :: Int
layBraces = let { a = 1
       ; b = 2 } in a + b

--  A case in a do block.
layCase :: Maybe Int
layCase = do
  x <- Just 2
  case x of
    2 -> Just 20
    _ -> Nothing

layCaseValue :: Int
layCaseValue = maybe 0 id layCase

--  A where after a case: it closes the case's block.
layWhere :: Int -> Int
layWhere x = case x of
    1 -> one
    _ -> other
  where one = 10
        other = 0

layWheres :: Int
layWheres = layWhere 1 + layWhere 2

--  Operators continuing an expression on later lines.
layOps :: Int
layOps = 1
  + 2
  * 3

--  A case on one line, its alternatives separated by a written ";".
layCaseLine :: Int
layCaseLine = case 1 of 1 -> 5; _ -> 0

--  A class whose block is empty, then the next declaration.
class LayEmpty a where

layAfterEmpty :: Int
layAfterEmpty = 4
