module QualifiedLink where
-- A constructor pattern and a class method through a qualified import
-- (#208). Code names Linked's type, constructors and class by Linked's
-- own names, which this module holds only as Linked.*.
import qualified Linked as L

qlArea :: L.LinkShape -> Int
qlArea (L.LinkSquare n) = n * n
qlArea L.LinkDot = 0

qlMake :: Int -> L.LinkShape
qlMake = L.linkMake

qlSquare :: Int
qlSquare = qlArea (qlMake 4)

qlDot :: Int
qlDot = qlArea L.LinkDot

qlSized x = L.linkSize x + 1

qlSize :: Int
qlSize = qlSized (L.LinkSquare 3)
