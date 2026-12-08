module test_55_strict_newtype where

--  A newtype's field cannot be strict (Haskell 2010, section 4.2.3).

newtype SnWrap = SnWrap !Int
