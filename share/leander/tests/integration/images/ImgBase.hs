module ImgBase (ImgShape(..), ImgSized(..), imgTotal, (|+|)) where

--  A module that the image tests (#167) write an image of, and then load
--  from it: a data type with derived instances, a class and an instance
--  of it, an operator with a fixity, a synonym, and a name it doesn't
--  export.

infixl 6 |+|

type ImgCount = Int

data ImgShape = ImgSquare Int | ImgRect Int Int
  deriving (Eq, Show)

class ImgSized a where
  imgSize :: a -> ImgCount

instance ImgSized ImgShape where
  imgSize (ImgSquare n) = n * n
  imgSize (ImgRect w h) = w * h

(|+|) :: ImgCount -> ImgCount -> ImgCount
a |+| b = a + b

imgTotal :: [ImgShape] -> ImgCount
imgTotal = foldr (\s n -> imgSize s |+| n) 0

imgHidden :: Int
imgHidden = 99
