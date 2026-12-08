module test_54_where_missing where

class WmDescribe a where
  wmDescribe :: a -> Int
  wmDescribe _ = 1

--  Something follows the instance head, and it isn't where.
instance WmDescribe Bool
  wmDescribe _ = 2
