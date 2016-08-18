{-# LANGUAGE BinaryLiterals        #-}
{-# LANGUAGE DataKinds             #-}

module Shift where
import Prelude hiding ((!!))
import CLaSH.Prelude
import CLaSH.Sized.Internal.BitVector
import Types

shft :: (Word32, BitVector 5, BitVector 2) -> Word32
shft (a, b, sfn) =
  case sfn of
    0b11 -> shftRA a b
    0b10 -> 0
    0b01 -> shiftR a (fromIntegral b)
    0b00 -> shiftL a (fromIntegral b)

shftRA :: Word32 -> BitVector 5 -> Word32
shftRA xs n = let base = if msb xs == 1 then 0xFFFFFFFF else 0x00000000 :: Word32
                  mask = shiftL base (32 - fromIntegral n) 
              in shiftR xs (fromIntegral n) .|. mask




testOneShift testNum (a, b, fn) expected = do
  let result = shft (a, b, fn)
  if result == expected
    then return ()
    else do let yap s x = putStrLn $ Prelude.concat [s, show x]
            putStrLn "------------------------------------------------------------"
            putStrLn "Fails"
            putStrLn ""

            yap "TestNum :         " testNum
            yap "a       :         " a
            yap "b       : sft amt " (fromIntegral b)
            yap "fn      :         " fn
            yap "result  :         " result
            yap "expected:         " expected

shiftTestClash = do
  testOneShift 1 (0x00000000, 0, 0b00) 0x00000000
  testOneShift 2 (0x00000000, 0, 0b01) 0x00000000
  testOneShift 3 (0x00000000, 0, 0b11) 0x00000000
  testOneShift 4 (0x00000000, 1, 0b00) 0x00000000
  testOneShift 5 (0x00000000, 1, 0b01) 0x00000000
  testOneShift 6 (0x00000000, 1, 0b11) 0x00000000
  testOneShift 7 (0x00000000, 2, 0b00) 0x00000000
  testOneShift 8 (0x00000000, 2, 0b01) 0x00000000
  testOneShift 9 (0x00000000, 2, 0b11) 0x00000000
  testOneShift 10 (0x00000000, 4, 0b00) 0x00000000
  testOneShift 11 (0x00000000, 4, 0b01) 0x00000000
  testOneShift 12 (0x00000000, 4, 0b11) 0x00000000
  testOneShift 13 (0x00000000, 8, 0b00) 0x00000000
  testOneShift 14 (0x00000000, 8, 0b01) 0x00000000
  testOneShift 15 (0x00000000, 8, 0b11) 0x00000000
  testOneShift 16 (0x00000000, 16, 0b00) 0x00000000
  testOneShift 17 (0x00000000, 16, 0b01) 0x00000000
  testOneShift 18 (0x00000000, 16, 0b11) 0x00000000
  testOneShift 19 (0x00000000, 31, 0b00) 0x00000000
  testOneShift 20 (0x00000000, 31, 0b01) 0x00000000
  testOneShift 21 (0x00000000, 31, 0b11) 0x00000000
  testOneShift 22 (0x00000001, 0, 0b00) 0x00000001
  testOneShift 23 (0x00000001, 0, 0b01) 0x00000001
  testOneShift 24 (0x00000001, 0, 0b11) 0x00000001
  testOneShift 25 (0x00000001, 1, 0b00) 0x00000002
  testOneShift 26 (0x00000001, 1, 0b01) 0x00000000
  testOneShift 27 (0x00000001, 1, 0b11) 0x00000000
  testOneShift 28 (0x00000001, 2, 0b00) 0x00000004
  testOneShift 29 (0x00000001, 2, 0b01) 0x00000000
  testOneShift 30 (0x00000001, 2, 0b11) 0x00000000
  testOneShift 31 (0x00000001, 4, 0b00) 0x00000010
  testOneShift 32 (0x00000001, 4, 0b01) 0x00000000
  testOneShift 33 (0x00000001, 4, 0b11) 0x00000000
  testOneShift 34 (0x00000001, 8, 0b00) 0x00000100
  testOneShift 35 (0x00000001, 8, 0b01) 0x00000000
  testOneShift 36 (0x00000001, 8, 0b11) 0x00000000
  testOneShift 37 (0x00000001, 16, 0b00) 0x00010000
  testOneShift 38 (0x00000001, 16, 0b01) 0x00000000
  testOneShift 39 (0x00000001, 16, 0b11) 0x00000000
  testOneShift 40 (0x00000001, 31, 0b00) 0x80000000
  testOneShift 41 (0x00000001, 31, 0b01) 0x00000000
  testOneShift 42 (0x00000001, 31, 0b11) 0x00000000
  testOneShift 43 (0xFFFFFFFF, 0, 0b00) 0xFFFFFFFF
  testOneShift 44 (0xFFFFFFFF, 0, 0b01) 0xFFFFFFFF
  testOneShift 45 (0xFFFFFFFF, 0, 0b11) 0xFFFFFFFF
  testOneShift 46 (0xFFFFFFFF, 1, 0b00) 0xFFFFFFFE
  testOneShift 47 (0xFFFFFFFF, 1, 0b01) 0x7FFFFFFF
  testOneShift 48 (0xFFFFFFFF, 1, 0b11) 0xFFFFFFFF
  testOneShift 49 (0xFFFFFFFF, 2, 0b00) 0xFFFFFFFC
  testOneShift 50 (0xFFFFFFFF, 2, 0b01) 0x3FFFFFFF
  testOneShift 51 (0xFFFFFFFF, 2, 0b11) 0xFFFFFFFF
  testOneShift 52 (0xFFFFFFFF, 4, 0b00) 0xFFFFFFF0
  testOneShift 53 (0xFFFFFFFF, 4, 0b01) 0x0FFFFFFF
  testOneShift 54 (0xFFFFFFFF, 4, 0b11) 0xFFFFFFFF
  testOneShift 55 (0xFFFFFFFF, 8, 0b00) 0xFFFFFF00
  testOneShift 56 (0xFFFFFFFF, 8, 0b01) 0x00FFFFFF
  testOneShift 57 (0xFFFFFFFF, 8, 0b11) 0xFFFFFFFF
  testOneShift 58 (0xFFFFFFFF, 16, 0b00) 0xFFFF0000
  testOneShift 59 (0xFFFFFFFF, 16, 0b01) 0x0000FFFF
  testOneShift 60 (0xFFFFFFFF, 16, 0b11) 0xFFFFFFFF
  testOneShift 61 (0xFFFFFFFF, 31, 0b00) 0x80000000
  testOneShift 62 (0xFFFFFFFF, 31, 0b01) 0x00000001
  testOneShift 63 (0xFFFFFFFF, 31, 0b11) 0xFFFFFFFF
  testOneShift 64 (0x12345678, 0, 0b00) 0x12345678
  testOneShift 65 (0x12345678, 0, 0b01) 0x12345678
  testOneShift 66 (0x12345678, 0, 0b11) 0x12345678
  testOneShift 67 (0x12345678, 1, 0b00) 0x2468ACF0
  testOneShift 68 (0x12345678, 1, 0b01) 0x091A2B3C
  testOneShift 69 (0x12345678, 1, 0b11) 0x091A2B3C
  testOneShift 70 (0x12345678, 2, 0b00) 0x48D159E0
  testOneShift 71 (0x12345678, 2, 0b01) 0x048D159E
  testOneShift 72 (0x12345678, 2, 0b11) 0x048D159E
  testOneShift 73 (0x12345678, 4, 0b00) 0x23456780
  testOneShift 74 (0x12345678, 4, 0b01) 0x01234567
  testOneShift 75 (0x12345678, 4, 0b11) 0x01234567
  testOneShift 76 (0x12345678, 8, 0b00) 0x34567800
  testOneShift 77 (0x12345678, 8, 0b01) 0x00123456
  testOneShift 78 (0x12345678, 8, 0b11) 0x00123456
  testOneShift 79 (0x12345678, 16, 0b00) 0x56780000
  testOneShift 80 (0x12345678, 16, 0b01) 0x00001234
  testOneShift 81 (0x12345678, 16, 0b11) 0x00001234
  testOneShift 82 (0x12345678, 31, 0b00) 0x00000000
  testOneShift 83 (0x12345678, 31, 0b01) 0x00000000
  testOneShift 84 (0x12345678, 31, 0b11) 0x00000000
  testOneShift 85 (0xFEDCBA98, 0, 0b00) 0xFEDCBA98
  testOneShift 86 (0xFEDCBA98, 0, 0b01) 0xFEDCBA98
  testOneShift 87 (0xFEDCBA98, 0, 0b11) 0xFEDCBA98
  testOneShift 88 (0xFEDCBA98, 1, 0b00) 0xFDB97530
  testOneShift 89 (0xFEDCBA98, 1, 0b01) 0x7F6E5D4C
  testOneShift 90 (0xFEDCBA98, 1, 0b11) 0xFF6E5D4C
  testOneShift 91 (0xFEDCBA98, 2, 0b00) 0xFB72EA60
  testOneShift 92 (0xFEDCBA98, 2, 0b01) 0x3FB72EA6
  testOneShift 93 (0xFEDCBA98, 2, 0b11) 0xFFB72EA6
  testOneShift 94 (0xFEDCBA98, 4, 0b00) 0xEDCBA980
  testOneShift 95 (0xFEDCBA98, 4, 0b01) 0x0FEDCBA9
  testOneShift 96 (0xFEDCBA98, 4, 0b11) 0xFFEDCBA9
  testOneShift 97 (0xFEDCBA98, 8, 0b00) 0xDCBA9800
  testOneShift 98 (0xFEDCBA98, 8, 0b01) 0x00FEDCBA
  testOneShift 99 (0xFEDCBA98, 8, 0b11) 0xFFFEDCBA
  testOneShift 100 (0xFEDCBA98, 16, 0b00) 0xBA980000
  testOneShift 101 (0xFEDCBA98, 16, 0b01) 0x0000FEDC
  testOneShift 102 (0xFEDCBA98, 16, 0b11) 0xFFFFFEDC
  testOneShift 103 (0xFEDCBA98, 31, 0b00) 0x00000000
  testOneShift 104 (0xFEDCBA98, 31, 0b01) 0x00000001
  testOneShift 105 (0xFEDCBA98, 31, 0b11) 0xFFFFFFFF
