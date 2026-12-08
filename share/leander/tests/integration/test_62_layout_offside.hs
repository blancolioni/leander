module test_62_layout_offside where

--  A method's equation to the left of the class's signatures ends the
--  class's block, so it is not a declaration the module can have (#191).

class LayShape a where
    layArea :: a -> Int
  layArea _ = 0
