module test_71_infix_constructors where

--  Infix constructors in data declarations (Haskell 2010, section 4.2.1;
--  #249).

infixl 6 :+
data Complex = Int :+ Int deriving (Eq, Ord, Show, Read)

infixr 5 :^:
data Tree a = Leaf a | Tree a :^: Tree a deriving (Eq, Show, Read)

--  An operator declared prefix, and a name declared infix.
data Pair = (:*) Int Int deriving (Eq, Show, Read)

data Range = Int `To` Int deriving (Eq, Show, Read)

realPart (a :+ _) = a
addC (a :+ b) (c :+ d) = (a + c) :+ (b + d)

leaves (Leaf _) = 1
leaves (l :^: r) = leaves l + leaves r

rightDepth (Leaf _) = 0
rightDepth (_ :^: r) = 1 + rightDepth r

--  Built and matched infix.
icConstruct = realPart (1 :+ 2) == 1 && addC (1 :+ 2) (3 :+ 4) == 4 :+ 6

--  Used prefix, and in a section.
icPrefix = (:+) 1 2 == 1 :+ 2 && map (0 :+) [1, 2] == [0 :+ 1, 0 :+ 2]

--  With its fixity: :+ is infixl 6, as + is, and :^: is infixr 5.
icFixity = realPart (1 + 2 :+ 3) == 3
           && rightDepth (Leaf 1 :^: Leaf 2 :^: Leaf 3) == 2
           && leaves (Leaf 1 :^: Leaf 2 :^: Leaf 3) == 3

--  An operator declared prefix, and a name declared infix.
icDeclaredPrefix = (case (:*) 2 3 of (:*) a b -> a * b) == 6
icDeclaredInfix = (case 1 `To` 5 of a `To` b -> b - a) == 4
                  && To 1 5 == 1 `To` 5

--  Derived Show and Read write and read them as declared (section 11.4).
icShow = show (1 :+ 2) == "1 :+ 2"
         && show (Just (1 :+ negate 2)) == "Just (1 :+ (-2))"
         && show (Leaf 1 :^: Leaf 2 :^: Leaf 3)
              == "Leaf 1 :^: (Leaf 2 :^: Leaf 3)"
         && show ((:*) 1 2) == "(:*) 1 2"
         && show (1 `To` 2) == "1 `To` 2"

icRead = read "1 :+ 2" == (1 :+ 2)
         && read " ( 3 :+ 4 ) " == (3 :+ 4)
         && read "(:*) 5 6" == (:*) 5 6
         && read "7 `To` 8" == 7 `To` 8
         && read (show t) == t
  where t = (Leaf 1 :^: Leaf 2) :^: Leaf (3 :: Int)

icOrd = compare (1 :+ 2) (1 :+ 3) == LT && max (2 :+ 0) (1 :+ 9) == 2 :+ 0
