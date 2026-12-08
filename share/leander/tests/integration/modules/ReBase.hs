module ReBase where
-- What the re-exporting modules pass on (#162, #168). The names are
-- unusual because Test_Module shares one handle across every fixture.

reBaseValue :: Int
reBaseValue = 7

reHidden :: Int
reHidden = 99

data ReShape = ReSquare Int | ReDot

class ReSized a where
  reSize :: a -> Int

instance ReSized ReShape where
  reSize (ReSquare n) = n * 10
  reSize ReDot = 1
