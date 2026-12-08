module Linked where
-- Reached only through a qualified import (#208). The names are unusual
-- because Test_Module shares one handle across every fixture.

data LinkShape = LinkSquare Int | LinkDot

class LinkSized a where
  linkSize :: a -> Int

instance LinkSized LinkShape where
  linkSize (LinkSquare n) = n * 10
  linkSize LinkDot = 1

linkMake :: Int -> LinkShape
linkMake = LinkSquare
