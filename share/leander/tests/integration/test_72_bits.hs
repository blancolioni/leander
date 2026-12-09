module test_72_bits where

import Data.Bits

--  Data.Bits on Int (#214). Each value is a check, True when the
--  operation behaves.

btAnd = (12 .&. 10) == (8 :: Int) && (negate 1 .&. 5) == (5 :: Int)

btOr = (12 .|. 10) == (14 :: Int) && (0 .|. 0) == (0 :: Int)

btXor = (12 `xor` 10) == (6 :: Int) && (7 `xor` 7) == (0 :: Int)

btComplement = complement 0 == (negate 1 :: Int)
               && complement 5 == (negate 6 :: Int)
               && complement (complement 42) == (42 :: Int)

btShift = shiftL 1 4 == (16 :: Int) && shiftR 16 4 == (1 :: Int)
          && shiftR (negate 16) 2 == (negate 4 :: Int)
          && shift 3 2 == (12 :: Int) && shift 12 (negate 2) == (3 :: Int)

--  A count of the word's width or more shifts every bit out.
btShiftFar = shiftL 1 64 == (0 :: Int) && shiftL 5 100 == (0 :: Int)
             && shiftR 5 64 == (0 :: Int)
             && shiftR (negate 5) 64 == (negate 1 :: Int)

btBits = bit 3 == (8 :: Int)
         && setBit 0 2 == (4 :: Int) && setBit 4 2 == (4 :: Int)
         && clearBit 7 1 == (5 :: Int) && clearBit 5 1 == (5 :: Int)
         && complementBit 5 0 == (4 :: Int)
         && testBit (5 :: Int) 0 && not (testBit (5 :: Int) 1)
         && zeroBits == (0 :: Int)

--  The Report's fixities: shifts above .&., above xor, above .|.
btFixity = (5 .|. 2 .&. 3) == (7 :: Int)
           && (1 `shiftL` 2 .&. 4) == (4 :: Int)
           && (1 .|. 6 `xor` 3) == (5 :: Int)

--  Modifier masks, as in xmonad's key bindings.
btShiftMask :: Int
btShiftMask = 1

btControlMask :: Int
btControlMask = 4

btMod4Mask :: Int
btMod4Mask = 64

btMasks = (btMod4Mask .|. btShiftMask) == 65
          && testBit (btMod4Mask .|. btControlMask) 2
          && (btMod4Mask .|. btShiftMask) .&. complement btShiftMask
             == btMod4Mask
