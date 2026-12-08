module ImgClient where

--  Compiled from source against ImgUse built from its image (#167): it
--  uses what ImgUse re-exports from ImgBase, and ImgBase's instances.

import ImgUse

imgClientTotal :: Int
imgClientTotal = imgTotal [ImgSquare 2, ImgRect 2 3]

imgClientEqual :: Bool
imgClientEqual = ImgSquare 2 == ImgSquare 2 && ImgSquare 2 /= ImgRect 2 2

imgClientShown :: Bool
imgClientShown = show (ImgRect 1 2) == "ImgRect 1 2"
