module ImgUse (ImgShape(..), imgTotal, imgUseArea, imgDouble) where

--  Imports ImgBase, and re-exports some of it, for the image tests
--  (#167): its image holds copies of what it reaches in ImgBase, so it is
--  good only while ImgBase is as it was.

import ImgBase

imgUseArea :: ImgShape -> Int
imgUseArea s = imgSize s |+| 1 * 2

imgDouble :: [ImgShape] -> Int
imgDouble xs = imgTotal (xs ++ xs)
