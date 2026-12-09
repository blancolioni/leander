module Data.Bits
  ( Bits(..)
  ) where

--  Bitwise operations, as in base's Data.Bits, for Int (#214). An Int
--  is a two's complement word as wide as the build's (30 bits in the
--  32-bit tagged word, 32 in the NaN-boxed one), and the operations work
--  on that word.
--
--  A shift by the word's width or more gives 0, or -1 for shiftR of a
--  negative number, as base does. A negative count is an error for
--  shiftL and shiftR; shift takes either sign.

infixl 8 `shift`, `shiftL`, `shiftR`
infixl 7 .&.
infixl 6 `xor`
infixl 5 .|.

foreign import skit "#bitAnd" #primIntAnd :: Int -> Int -> Int
foreign import skit "#bitOr" #primIntOr :: Int -> Int -> Int
foreign import skit "#bitXor" #primIntXor :: Int -> Int -> Int
foreign import skit "#shiftL" #primIntShiftL :: Int -> Int -> Int
foreign import skit "#shiftR" #primIntShiftR :: Int -> Int -> Int

class Eq a => Bits a where
    (.&.) :: a -> a -> a
    (.|.) :: a -> a -> a
    xor :: a -> a -> a
    complement :: a -> a
    shift :: a -> Int -> a
    shiftL :: a -> Int -> a
    shiftR :: a -> Int -> a
    zeroBits :: a
    bit :: Int -> a
    setBit :: a -> Int -> a
    clearBit :: a -> Int -> a
    complementBit :: a -> Int -> a
    testBit :: a -> Int -> Bool

    shift x n = if n >= 0 then shiftL x n else shiftR x (negate n)
    setBit x i = x .|. bit i
    clearBit x i = x .&. complement (bit i)
    complementBit x i = x `xor` bit i
    testBit x i = (x .&. bit i) /= zeroBits

instance Bits Int where
    (.&.) = #primIntAnd
    (.|.) = #primIntOr
    xor = #primIntXor
    complement x = negate x - 1
    shiftL x n = if n < 0 then error "Data.Bits.shiftL: negative shift"
                 else #primIntShiftL x n
    shiftR x n = if n < 0 then error "Data.Bits.shiftR: negative shift"
                 else #primIntShiftR x n
    zeroBits = 0
    bit i = shiftL 1 i
