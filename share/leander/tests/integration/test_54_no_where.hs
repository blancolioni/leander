module test_54_no_where where

--  A class or instance declaration need not have a where (Haskell 2010,
--  sections 4.3.1 and 4.3.2; issue #189).

class NwDescribe a where
  nwDescribe :: a -> Int
  nwDescribe _ = 1

--  A class with a superclass and no methods.
class NwDescribe a => NwLabelled a

nwLabel :: NwLabelled a => a -> Int
nwLabel x = nwDescribe x + 10

instance NwDescribe Bool
instance NwDescribe Char where
  nwDescribe _ = 2

nwBool = nwDescribe True
nwChar = nwDescribe 'x'
nwLabelled = nwLabel True

--  The last declaration in the file.
instance NwLabelled Bool
