{-# LANGUAGE BinaryLiterals #-}
{-# LANGUAGE DataKinds             #-}
{-# LANGUAGE DeriveDataTypeable    #-}
{-# LANGUAGE FlexibleContexts      #-}
{-# LANGUAGE KindSignatures        #-}
{-# LANGUAGE MagicHash             #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE TemplateHaskell       #-}
{-# LANGUAGE TypeFamilies          #-}
{-# LANGUAGE TypeOperators         #-}
{-# LANGUAGE UndecidableInstances  #-}

module ALU where
import           Prelude hiding ((!!))
import           CLaSH.Prelude
import qualified CLaSH.Sized.BitVector as CSB
import           CLaSH.Sized.Vector
import qualified CLaSH.Sized.Vector as CSV
import           CLaSH.Util
import qualified CLaSH.Sized.Internal.BitVector as CSIB

-- The goal of this project is to create a easy to modify Beta
import qualified Arith as Arith
import Types

alu :: BitVector 6 -> Word32 -> Word32 -> Word32
alu fn a b =
  let afn = slice d0 d0 fn
      Arith s z v n = Arith.arith (afn, a, b) -- a + b
  in case slice d5 d4 fn of
    -- compares
    0 -> case slice d2 d0 fn of
      -- CMPEQ          
      3 -> if a == b then 1 else  0 
      -- CMPLT
      5 -> if a < b then 1 else 0
      -- CMPLE
      7 -> if a <= b then 1 else 0
      _ -> 0xC0DE0001
      
    -- adder
    1 -> s

    -- bool
    2 ->  case slice d3 d0 fn of
      -- 101000 AND Y[i] = A[i] · B[i]
      0x8 -> CSIB.and# a b
      -- 101110 OR Y[i] = A[i] + B[i]
      0xE -> CSIB.or# a b
      -- 100110 XOR Y[i] = A[i] ⊕ B[i]
      0x6 -> CSIB.xor# a b
      -- 101001 XNOR Y[i] = ~(A[i] ⊕ B[i])
      0x9 -> CSIB.complement# $ CSIB.or# a b
      -- 101010 “A” Y = A
      0xA -> a
      _ -> 0xC0DE0003

    -- shift
    3 -> case slice d3 d0 fn of
      -- 110000 SHL Y = A << B
      0 -> CSIB.shiftL# a (fromIntegral $ CSIB.toInteger# b)
      -- 110001 SHR Y = A >> B
      1 -> CSIB.shiftR# a (fromIntegral $ CSIB.toInteger# b)
      -- 110011 SRA Y = A >> B (sign extended)
      -- BUG THIS NEEDS TO BE ARITHMETIC SHIFT RIGHT.
      3 -> CSIB.shiftR# a (fromIntegral $ CSIB.toInteger# b)
      _ -> 0xC0DE0004
        
topEntity = alu

test_alu testNum fn a b y = do
  print (testNum, if alu fn a b == y
                  then "passes"
                  else show $ ("fails", alu fn a b))

alu_test :: IO ()
alu_test = do
  -- 100000 LLH //   1: fn=F0000, a=0xff00ff00, b=0xffff0000, y=0x00000000
  -- test_alu 1 0b100000 0xff00ff00 0xffff0000 (0x00000000, 0, 0, 1)
  -- 100001 LLH //   2: fn=F0001, a=0xff00ff00, b=0xffff0000, y=0x000000ff  
  -- test_alu 2 0b100001 0xff00ff00 0xffff0000 (0x000000ff, 0, 0, 1)

  -- 100010 LLH //   3: fn=F0010, a=0xff00ff00, b=0xffff0000, y=0x0000ff00
  -- 100010 LLH    3 a=0xff00ff00, b=0xffff0000, y=0x0000ff00
  -- 100011 LLH //   4: fn=F0011, a=0xff00ff00, b=0xffff0000, y=0x0000ffff
  -- 100011 LLH    4 a=0xff00ff00, b=0xffff0000, y=0x0000ffff
  -- 100100 LLH //   5: fn=F0100, a=0xff00ff00, b=0xffff0000, y=0x00ff0000
  -- 100100 LLH    5 a=0xff00ff00, b=0xffff0000, y=0x00ff0000
  -- 100101 LLH //   6: fn=F0101, a=0xff00ff00, b=0xffff0000, y=0x00ff00ff
  -- 100101 LLH    6 a=0xff00ff00, b=0xffff0000, y=0x00ff00ff
  -- test_alu 6 0b100101 0xff00ff00 0xffff0000 0x00ff00ff
  -- 100110 LLH //   7: fn=  XOR, a=0xff00ff00, b=0xffff0000, y=0x00ffff00
  test_alu 7 0b100110 0xff00ff00 0xffff0000 0x00ffff00
  -- 100111 LLH //   8: fn=F0111, a=0xff00ff00, b=0xffff0000, y=0x00ffffff
  test_alu 8 0b100111 0xff00ff00 0xffff0000 0x00ffffff
  -- 101000 LLH //   9: fn=  AND, a=0xff00ff00, b=0xffff0000, y=0xff000000
  test_alu 9 0b101000 0xff00ff00 0xffff0000 0xff000000
  {-
  -- 101001 LLH //  10: fn= XNOR, a=0xff00ff00, b=0xffff0000, y=0xff0000ff
  0b101001 001   10 a=0xff00ff00, b=0xffff0000, y=0xff0000ff
  -- 101010 LLH //  11: fn=    A, a=0xff00ff00, b=0xffff0000, y=0xff00ff00
  0b101010 001   11 a=0xff00ff00, b=0xffff0000, y=0xff00ff00
  -- 101011 LLH //  12: fn=F1011, a=0xff00ff00, b=0xffff0000, y=0xff00ffff
  0b101011 001   12 a=0xff00ff00, b=0xffff0000, y=0xff00ffff
  -- 101100 LLH //  13: fn=F1100, a=0xff00ff00, b=0xffff0000, y=0xffff0000
  0b101100 001   13 a=0xff00ff00, b=0xffff0000, y=0xffff0000
  -- 101101 LLH //  14: fn=F1101, a=0xff00ff00, b=0xffff0000, y=0xffff00ff
  0b101101 001   14 a=0xff00ff00, b=0xffff0000, y=0xffff00ff
  -- 101110 LLH //  15: fn=   OR, a=0xff00ff00, b=0xffff0000, y=0xffffff00
  0b101110 001   15 a=0xff00ff00, b=0xffff0000, y=0xffffff00
  -- 101111 LLH //  16: fn=F1111, a=0xff00ff00, b=0xffff0000, y=0xffffffff
  0b101111 001   16 a=0xff00ff00, b=0xffff0000, y=0xffffffff
  -- 110000 HLL //  17: fn=  SHL, a=0x00000000, b=0x00000000, y=0x00000000
  0b110000 100   17 a=0x00000000, b=0x00000000, y=0x00000000
  -- 110001 HLL //  18: fn=  SHR, a=0x00000000, b=0x00000000, y=0x00000000
  0b110001 100   18 a=0x00000000, b=0x00000000, y=0x00000000
  -- 110011 HLL //  19: fn=  SRA, a=0x00000000, b=0x00000000, y=0x00000000
  0b110011 100   19 a=0x00000000, b=0x00000000, y=0x00000000
  -- 110000 LLL //  20: fn=  SHL, a=0x00000000, b=0x00000001, y=0x00000000
  0b110000 000   20 a=0x00000000, b=0x00000001, y=0x00000000
  -- 110001 LLH //  21: fn=  SHR, a=0x00000000, b=0x00000001, y=0x00000000
  0b110001 001   21 a=0x00000000, b=0x00000001, y=0x00000000
  -- 110011 LLH //  22: fn=  SRA, a=0x00000000, b=0x00000001, y=0x00000000
  0b110011 001   22 a=0x00000000, b=0x00000001, y=0x00000000
  -- 110000 LLL //  23: fn=  SHL, a=0x00000000, b=0x00000002, y=0x00000000
  0b110000 000   23 a=0x00000000, b=0x00000002, y=0x00000000
  -- 110001 LLH //  24: fn=  SHR, a=0x00000000, b=0x00000002, y=0x00000000
  0b110001 001   24 a=0x00000000, b=0x00000002, y=0x00000000
  -- 110011 LLH //  25: fn=  SRA, a=0x00000000, b=0x00000002, y=0x00000000
  0b110011 001   25 a=0x00000000, b=0x00000002, y=0x00000000
  -- 110000 LLL //  26: fn=  SHL, a=0x00000000, b=0x00000004, y=0x00000000
  0b110000 000   26 a=0x00000000, b=0x00000004, y=0x00000000
  -- 110001 LLH //  27: fn=  SHR, a=0x00000000, b=0x00000004, y=0x00000000
  0b110001 001   27 a=0x00000000, b=0x00000004, y=0x00000000
  -- 110011 LLH //  28: fn=  SRA, a=0x00000000, b=0x00000004, y=0x00000000
  0b110011 001   28 a=0x00000000, b=0x00000004, y=0x00000000
  -- 110000 LLL //  29: fn=  SHL, a=0x00000000, b=0x00000008, y=0x00000000
  0b110000 000   29 a=0x00000000, b=0x00000008, y=0x00000000
  -- 110001 LLH //  30: fn=  SHR, a=0x00000000, b=0x00000008, y=0x00000000
  0b110001 001   30 a=0x00000000, b=0x00000008, y=0x00000000
  -- 110011 LLH //  31: fn=  SRA, a=0x00000000, b=0x00000008, y=0x00000000
  0b110011 001   31 a=0x00000000, b=0x00000008, y=0x00000000
  -- 110000 LLL //  32: fn=  SHL, a=0x00000000, b=0x00000010, y=0x00000000
  0b110000 000   32 a=0x00000000, b=0x00000010, y=0x00000000
  -- 110001 LLH //  33: fn=  SHR, a=0x00000000, b=0x00000010, y=0x00000000
  0b110001 001   33 a=0x00000000, b=0x00000010, y=0x00000000
  -- 110011 LLH //  34: fn=  SRA, a=0x00000000, b=0x00000010, y=0x00000000
  0b110011 001   34 a=0x00000000, b=0x00000010, y=0x00000000
  -- 110000 LLL //  35: fn=  SHL, a=0x00000000, b=0x0000001f, y=0x00000000
  0b110000 000   35 a=0x00000000, b=0x0000001f, y=0x00000000
  -- 110001 LLH //  36: fn=  SHR, a=0x00000000, b=0x0000001f, y=0x00000000
  0b110001 001   36 a=0x00000000, b=0x0000001f, y=0x00000000
  -- 110011 LLH //  37: fn=  SRA, a=0x00000000, b=0x0000001f, y=0x00000000
  0b110011 001   37 a=0x00000000, b=0x0000001f, y=0x00000000
  -- 110000 LLL //  38: fn=  SHL, a=0x00000001, b=0x00000000, y=0x00000001
  0b110000 000   38 a=0x00000001, b=0x00000000, y=0x00000001
  -- 110001 LLL //  39: fn=  SHR, a=0x00000001, b=0x00000000, y=0x00000001
  0b110001 000   39 a=0x00000001, b=0x00000000, y=0x00000001
  -- 110011 LLL //  40: fn=  SRA, a=0x00000001, b=0x00000000, y=0x00000001
  0b110011 000   40 a=0x00000001, b=0x00000000, y=0x00000001
  -- 110000 LLL //  41: fn=  SHL, a=0x00000001, b=0x00000001, y=0x00000002
  0b110000 000   41 a=0x00000001, b=0x00000001, y=0x00000002
  -- 110001 HLL //  42: fn=  SHR, a=0x00000001, b=0x00000001, y=0x00000000
  0b110001 100   42 a=0x00000001, b=0x00000001, y=0x00000000
  -- 110011 HLL //  43: fn=  SRA, a=0x00000001, b=0x00000001, y=0x00000000
  0b110011 100   43 a=0x00000001, b=0x00000001, y=0x00000000
  -- 110000 LLL //  44: fn=  SHL, a=0x00000001, b=0x00000002, y=0x00000004
  0b110000 000   44 a=0x00000001, b=0x00000002, y=0x00000004
  -- 110001 LLH //  45: fn=  SHR, a=0x00000001, b=0x00000002, y=0x00000000
  0b110001 001   45 a=0x00000001, b=0x00000002, y=0x00000000
  -- 110011 LLH //  46: fn=  SRA, a=0x00000001, b=0x00000002, y=0x00000000
  0b110011 001   46 a=0x00000001, b=0x00000002, y=0x00000000
  -- 110000 LLL //  47: fn=  SHL, a=0x00000001, b=0x00000004, y=0x00000010
  0b110000 000   47 a=0x00000001, b=0x00000004, y=0x00000010
  -- 110001 LLH //  48: fn=  SHR, a=0x00000001, b=0x00000004, y=0x00000000
  0b110001 001   48 a=0x00000001, b=0x00000004, y=0x00000000
  -- 110011 LLH //  49: fn=  SRA, a=0x00000001, b=0x00000004, y=0x00000000
  0b110011 001   49 a=0x00000001, b=0x00000004, y=0x00000000
  -- 110000 LLL //  50: fn=  SHL, a=0x00000001, b=0x00000008, y=0x00000100
  0b110000 000   50 a=0x00000001, b=0x00000008, y=0x00000100
  -- 110001 LLH //  51: fn=  SHR, a=0x00000001, b=0x00000008, y=0x00000000
  0b110001 001   51 a=0x00000001, b=0x00000008, y=0x00000000
  -- 110011 LLH //  52: fn=  SRA, a=0x00000001, b=0x00000008, y=0x00000000
  0b110011 001   52 a=0x00000001, b=0x00000008, y=0x00000000
  -- 110000 LLL //  53: fn=  SHL, a=0x00000001, b=0x00000010, y=0x00010000
  0b110000 000   53 a=0x00000001, b=0x00000010, y=0x00010000
  -- 110001 LLH //  54: fn=  SHR, a=0x00000001, b=0x00000010, y=0x00000000
  0b110001 001   54 a=0x00000001, b=0x00000010, y=0x00000000
  -- 110011 LLH //  55: fn=  SRA, a=0x00000001, b=0x00000010, y=0x00000000
  0b110011 001   55 a=0x00000001, b=0x00000010, y=0x00000000
  -- 110000 LLL //  56: fn=  SHL, a=0x00000001, b=0x0000001f, y=0x80000000
  0b110000 000   56 a=0x00000001, b=0x0000001f, y=0x80000000
  -- 110001 LLH //  57: fn=  SHR, a=0x00000001, b=0x0000001f, y=0x00000000
  0b110001 001   57 a=0x00000001, b=0x0000001f, y=0x00000000
  -- 110011 LLH //  58: fn=  SRA, a=0x00000001, b=0x0000001f, y=0x00000000
  0b110011 001   58 a=0x00000001, b=0x0000001f, y=0x00000000
  -- 110000 LLH //  59: fn=  SHL, a=0xffffffff, b=0x00000000, y=0xffffffff
  0b110000 001   59 a=0xffffffff, b=0x00000000, y=0xffffffff
  -- 110001 LLH //  60: fn=  SHR, a=0xffffffff, b=0x00000000, y=0xffffffff
  0b110001 001   60 a=0xffffffff, b=0x00000000, y=0xffffffff
  -- 110011 LLH //  61: fn=  SRA, a=0xffffffff, b=0x00000000, y=0xffffffff
  0b110011 001   61 a=0xffffffff, b=0x00000000, y=0xffffffff
  -- 110000 HLL //  62: fn=  SHL, a=0xffffffff, b=0x00000001, y=0xfffffffe
  0b110000 100   62 a=0xffffffff, b=0x00000001, y=0xfffffffe
  -- 110001 LLH //  63: fn=  SHR, a=0xffffffff, b=0x00000001, y=0x7fffffff
  0b110001 001   63 a=0xffffffff, b=0x00000001, y=0x7fffffff
  -- 110011 LLH //  64: fn=  SRA, a=0xffffffff, b=0x00000001, y=0xffffffff
  0b110011 001   64 a=0xffffffff, b=0x00000001, y=0xffffffff
  -- 110000 LLL //  65: fn=  SHL, a=0xffffffff, b=0x00000002, y=0xfffffffc
  0b110000 000   65 a=0xffffffff, b=0x00000002, y=0xfffffffc
  -- 110001 LLH //  66: fn=  SHR, a=0xffffffff, b=0x00000002, y=0x3fffffff
  0b110001 001   66 a=0xffffffff, b=0x00000002, y=0x3fffffff
  -- 110011 LLH //  67: fn=  SRA, a=0xffffffff, b=0x00000002, y=0xffffffff
  0b110011 001   67 a=0xffffffff, b=0x00000002, y=0xffffffff
  -- 110000 LLL //  68: fn=  SHL, a=0xffffffff, b=0x00000004, y=0xfffffff0
  0b110000 000   68 a=0xffffffff, b=0x00000004, y=0xfffffff0
  -- 110001 LLH //  69: fn=  SHR, a=0xffffffff, b=0x00000004, y=0x0fffffff
  0b110001 001   69 a=0xffffffff, b=0x00000004, y=0x0fffffff
  -- 110011 LLH //  70: fn=  SRA, a=0xffffffff, b=0x00000004, y=0xffffffff
  0b110011 001   70 a=0xffffffff, b=0x00000004, y=0xffffffff
  -- 110000 LLL //  71: fn=  SHL, a=0xffffffff, b=0x00000008, y=0xffffff00
  0b110000 000   71 a=0xffffffff, b=0x00000008, y=0xffffff00
  -- 110001 LLH //  72: fn=  SHR, a=0xffffffff, b=0x00000008, y=0x00ffffff
  0b110001 001   72 a=0xffffffff, b=0x00000008, y=0x00ffffff
  -- 110011 LLH //  73: fn=  SRA, a=0xffffffff, b=0x00000008, y=0xffffffff
  0b110011 001   73 a=0xffffffff, b=0x00000008, y=0xffffffff
  -- 110000 LLL //  74: fn=  SHL, a=0xffffffff, b=0x00000010, y=0xffff0000
  0b110000 000   74 a=0xffffffff, b=0x00000010, y=0xffff0000
  -- 110001 LLH //  75: fn=  SHR, a=0xffffffff, b=0x00000010, y=0x0000ffff
  0b110001 001   75 a=0xffffffff, b=0x00000010, y=0x0000ffff
  -- 110011 LLH //  76: fn=  SRA, a=0xffffffff, b=0x00000010, y=0xffffffff
  0b110011 001   76 a=0xffffffff, b=0x00000010, y=0xffffffff
  -- 110000 LLL //  77: fn=  SHL, a=0xffffffff, b=0x0000001f, y=0x80000000
  0b110000 000   77 a=0xffffffff, b=0x0000001f, y=0x80000000
  -- 110001 LLH //  78: fn=  SHR, a=0xffffffff, b=0x0000001f, y=0x00000001
  0b110001 001   78 a=0xffffffff, b=0x0000001f, y=0x00000001
  -- 110011 LLH //  79: fn=  SRA, a=0xffffffff, b=0x0000001f, y=0xffffffff
  0b110011 001   79 a=0xffffffff, b=0x0000001f, y=0xffffffff
  -- 110000 LLL //  80: fn=  SHL, a=0x12345678, b=0x00000000, y=0x12345678
  0b110000 000   80 a=0x12345678, b=0x00000000, y=0x12345678
  -- 110001 LLL //  81: fn=  SHR, a=0x12345678, b=0x00000000, y=0x12345678
  0b110001 000   81 a=0x12345678, b=0x00000000, y=0x12345678
  -- 110011 LLL //  82: fn=  SRA, a=0x12345678, b=0x00000000, y=0x12345678
  0b110011 000   82 a=0x12345678, b=0x00000000, y=0x12345678
  -- 110000 LLL //  83: fn=  SHL, a=0x12345678, b=0x00000001, y=0x2468acf0
  0b110000 000   83 a=0x12345678, b=0x00000001, y=0x2468acf0
  -- 110001 LLL //  84: fn=  SHR, a=0x12345678, b=0x00000001, y=0x091a2b3c
  0b110001 000   84 a=0x12345678, b=0x00000001, y=0x091a2b3c
  -- 110011 LLL //  85: fn=  SRA, a=0x12345678, b=0x00000001, y=0x091a2b3c
  0b110011 000   85 a=0x12345678, b=0x00000001, y=0x091a2b3c
  -- 110000 LLL //  86: fn=  SHL, a=0x12345678, b=0x00000002, y=0x48d159e0
  0b110000 000   86 a=0x12345678, b=0x00000002, y=0x48d159e0
  -- 110001 LLL //  87: fn=  SHR, a=0x12345678, b=0x00000002, y=0x048d159e
  0b110001 000   87 a=0x12345678, b=0x00000002, y=0x048d159e
  -- 110011 LLL //  88: fn=  SRA, a=0x12345678, b=0x00000002, y=0x048d159e
  0b110011 000   88 a=0x12345678, b=0x00000002, y=0x048d159e
  -- 110000 LLL //  89: fn=  SHL, a=0x12345678, b=0x00000004, y=0x23456780
  0b110000 000   89 a=0x12345678, b=0x00000004, y=0x23456780
  -- 110001 LLL //  90: fn=  SHR, a=0x12345678, b=0x00000004, y=0x01234567
  0b110001 000   90 a=0x12345678, b=0x00000004, y=0x01234567
  -- 110011 LLL //  91: fn=  SRA, a=0x12345678, b=0x00000004, y=0x01234567
  0b110011 000   91 a=0x12345678, b=0x00000004, y=0x01234567
  -- 110000 LLL //  92: fn=  SHL, a=0x12345678, b=0x00000008, y=0x34567800
  0b110000 000   92 a=0x12345678, b=0x00000008, y=0x34567800
  -- 110001 LLL //  93: fn=  SHR, a=0x12345678, b=0x00000008, y=0x00123456
  0b110001 000   93 a=0x12345678, b=0x00000008, y=0x00123456
  -- 110011 LLL //  94: fn=  SRA, a=0x12345678, b=0x00000008, y=0x00123456
  0b110011 000   94 a=0x12345678, b=0x00000008, y=0x00123456
  -- 110000 LLL //  95: fn=  SHL, a=0x12345678, b=0x00000010, y=0x56780000
  0b110000 000   95 a=0x12345678, b=0x00000010, y=0x56780000
  -- 110001 LLL //  96: fn=  SHR, a=0x12345678, b=0x00000010, y=0x00001234
  0b110001 000   96 a=0x12345678, b=0x00000010, y=0x00001234
  -- 110011 LLL //  97: fn=  SRA, a=0x12345678, b=0x00000010, y=0x00001234
  0b110011 000   97 a=0x12345678, b=0x00000010, y=0x00001234
  -- 110000 LLL //  98: fn=  SHL, a=0x12345678, b=0x0000001f, y=0x00000000
  0b110000 000   98 a=0x12345678, b=0x0000001f, y=0x00000000
  -- 110001 LLL //  99: fn=  SHR, a=0x12345678, b=0x0000001f, y=0x00000000
  0b110001 000   99 a=0x12345678, b=0x0000001f, y=0x00000000
  -- 110011 LLL // 100: fn=  SRA, a=0x12345678, b=0x0000001f, y=0x00000000
  0b110011 000  100 a=0x12345678, b=0x0000001f, y=0x00000000
  -- 110000 LLH // 101: fn=  SHL, a=0xfedcab98, b=0x00000000, y=0xfedcab98
  0b110000 001  101 a=0xfedcab98, b=0x00000000, y=0xfedcab98
  -- 110001 LLH // 102: fn=  SHR, a=0xfedcab98, b=0x00000000, y=0xfedcab98
  0b110001 001  102 a=0xfedcab98, b=0x00000000, y=0xfedcab98
  -- 110011 LLH // 103: fn=  SRA, a=0xfedcab98, b=0x00000000, y=0xfedcab98
  0b110011 001  103 a=0xfedcab98, b=0x00000000, y=0xfedcab98
  -- 110000 LLH // 104: fn=  SHL, a=0xfedcab98, b=0x00000001, y=0xfdb95730
  0b110000 001  104 a=0xfedcab98, b=0x00000001, y=0xfdb95730
  -- 110001 LLH // 105: fn=  SHR, a=0xfedcab98, b=0x00000001, y=0x7f6e55cc
  0b110001 001  105 a=0xfedcab98, b=0x00000001, y=0x7f6e55cc
  -- 110011 LLH // 106: fn=  SRA, a=0xfedcab98, b=0x00000001, y=0xff6e55cc
  0b110011 001  106 a=0xfedcab98, b=0x00000001, y=0xff6e55cc
  -- 110000 LLH // 107: fn=  SHL, a=0xfedcab98, b=0x00000002, y=0xfb72ae60
  0b110000 001  107 a=0xfedcab98, b=0x00000002, y=0xfb72ae60
  -- 110001 LLH // 108: fn=  SHR, a=0xfedcab98, b=0x00000002, y=0x3fb72ae6
  0b110001 001  108 a=0xfedcab98, b=0x00000002, y=0x3fb72ae6
  -- 110011 LLH // 109: fn=  SRA, a=0xfedcab98, b=0x00000002, y=0xffb72ae6
  0b110011 001  109 a=0xfedcab98, b=0x00000002, y=0xffb72ae6
  -- 110000 LLH // 110: fn=  SHL, a=0xfedcab98, b=0x00000004, y=0xedcab980
  0b110000 001  110 a=0xfedcab98, b=0x00000004, y=0xedcab980
  -- 110001 LLH // 111: fn=  SHR, a=0xfedcab98, b=0x00000004, y=0x0fedcab9
  0b110001 001  111 a=0xfedcab98, b=0x00000004, y=0x0fedcab9
  -- 110011 LLH // 112: fn=  SRA, a=0xfedcab98, b=0x00000004, y=0xffedcab9
  0b110011 001  112 a=0xfedcab98, b=0x00000004, y=0xffedcab9
  -- 110000 LLH // 113: fn=  SHL, a=0xfedcab98, b=0x00000008, y=0xdcab9800
  0b110000 001  113 a=0xfedcab98, b=0x00000008, y=0xdcab9800
  -- 110001 LLH // 114: fn=  SHR, a=0xfedcab98, b=0x00000008, y=0x00fedcab
  0b110001 001  114 a=0xfedcab98, b=0x00000008, y=0x00fedcab
  -- 110011 LLH // 115: fn=  SRA, a=0xfedcab98, b=0x00000008, y=0xfffedcab
  0b110011 001  115 a=0xfedcab98, b=0x00000008, y=0xfffedcab
  -- 110000 LLH // 116: fn=  SHL, a=0xfedcab98, b=0x00000010, y=0xab980000
  0b110000 001  116 a=0xfedcab98, b=0x00000010, y=0xab980000
  -- 110001 LLH // 117: fn=  SHR, a=0xfedcab98, b=0x00000010, y=0x0000fedc
  0b110001 001  117 a=0xfedcab98, b=0x00000010, y=0x0000fedc
  -- 110011 LLH // 118: fn=  SRA, a=0xfedcab98, b=0x00000010, y=0xfffffedc
  0b110011 001  118 a=0xfedcab98, b=0x00000010, y=0xfffffedc
  -- 110000 LLH // 119: fn=  SHL, a=0xfedcab98, b=0x0000001f, y=0x00000000
  0b110000 001  119 a=0xfedcab98, b=0x0000001f, y=0x00000000
  -- 110001 LLH // 120: fn=  SHR, a=0xfedcab98, b=0x0000001f, y=0x00000001
  0b110001 001  120 a=0xfedcab98, b=0x0000001f, y=0x00000001
  -- 110011 LLH // 121: fn=  SRA, a=0xfedcab98, b=0x0000001f, y=0xffffffff
  0b110011 001  121 a=0xfedcab98, b=0x0000001f, y=0xffffffff
  -- 010000 HLL // 122: fn=  ADD, a=0x00000000, b=0x00000000, y=0x00000000
  0b010000 100  122 a=0x00000000, b=0x00000000, y=0x00000000
  -- 010000 LLL // 123: fn=  ADD, a=0x00000000, b=0x00000001, y=0x00000001
  0b010000 000  123 a=0x00000000, b=0x00000001, y=0x00000001
  -- 010000 LLH // 124: fn=  ADD, a=0x00000000, b=0x-0000001, y=0xffffffff
  0b010000 001  124 a=0x00000000, b=0x-0000001, y=0xffffffff
  -- 010000 LLH // 125: fn=  ADD, a=0x00000000, b=0xaaaaaaaa, y=0xaaaaaaaa
  0b010000 001  125 a=0x00000000, b=0xaaaaaaaa, y=0xaaaaaaaa
  -- 010000 LLL // 126: fn=  ADD, a=0x00000000, b=0x55555555, y=0x55555555
  0b010000 000  126 a=0x00000000, b=0x55555555, y=0x55555555
  -- 010000 LLL // 127: fn=  ADD, a=0x00000001, b=0x00000000, y=0x00000001
  0b010000 000  127 a=0x00000001, b=0x00000000, y=0x00000001
  -- 010000 LLL // 128: fn=  ADD, a=0x00000001, b=0x00000001, y=0x00000002
  0b010000 000  128 a=0x00000001, b=0x00000001, y=0x00000002
  -- 010000 HLL // 129: fn=  ADD, a=0x00000001, b=0x-0000001, y=0x00000000
  0b010000 100  129 a=0x00000001, b=0x-0000001, y=0x00000000
  -- 010000 LLH // 130: fn=  ADD, a=0x00000001, b=0xaaaaaaaa, y=0xaaaaaaab
  0b010000 001  130 a=0x00000001, b=0xaaaaaaaa, y=0xaaaaaaab
  -- 010000 LLL // 131: fn=  ADD, a=0x00000001, b=0x55555555, y=0x55555556
  0b010000 000  131 a=0x00000001, b=0x55555555, y=0x55555556
  -- 010000 LLH // 132: fn=  ADD, a=0x-0000001, b=0x00000000, y=0xffffffff
  0b010000 001  132 a=0x-0000001, b=0x00000000, y=0xffffffff
  -- 010000 HLL // 133: fn=  ADD, a=0x-0000001, b=0x00000001, y=0x00000000
  0b010000 100  133 a=0x-0000001, b=0x00000001, y=0x00000000
  -- 010000 LLH // 134: fn=  ADD, a=0x-0000001, b=0x-0000001, y=0xfffffffe
  0b010000 001  134 a=0x-0000001, b=0x-0000001, y=0xfffffffe
  -- 010000 LLH // 135: fn=  ADD, a=0x-0000001, b=0xaaaaaaaa, y=0xaaaaaaa9
  0b010000 001  135 a=0x-0000001, b=0xaaaaaaaa, y=0xaaaaaaa9
  -- 010000 LLL // 136: fn=  ADD, a=0x-0000001, b=0x55555555, y=0x55555554
  0b010000 000  136 a=0x-0000001, b=0x55555555, y=0x55555554
  -- 010000 LLH // 137: fn=  ADD, a=0xaaaaaaaa, b=0x00000000, y=0xaaaaaaaa
  0b010000 001  137 a=0xaaaaaaaa, b=0x00000000, y=0xaaaaaaaa
  -- 010000 LLH // 138: fn=  ADD, a=0xaaaaaaaa, b=0x00000001, y=0xaaaaaaab
  0b010000 001  138 a=0xaaaaaaaa, b=0x00000001, y=0xaaaaaaab
  -- 010000 LLH // 139: fn=  ADD, a=0xaaaaaaaa, b=0x-0000001, y=0xaaaaaaa9
  0b010000 001  139 a=0xaaaaaaaa, b=0x-0000001, y=0xaaaaaaa9
  -- 010000 LHL // 140: fn=  ADD, a=0xaaaaaaaa, b=0xaaaaaaaa, y=0x55555554
  0b010000 010  140 a=0xaaaaaaaa, b=0xaaaaaaaa, y=0x55555554
  -- 010000 LLH // 141: fn=  ADD, a=0xaaaaaaaa, b=0x55555555, y=0xffffffff
  0b010000 001  141 a=0xaaaaaaaa, b=0x55555555, y=0xffffffff
  -- 010000 LLL // 142: fn=  ADD, a=0x55555555, b=0x00000000, y=0x55555555
  0b010000 000  142 a=0x55555555, b=0x00000000, y=0x55555555
  -- 010000 LLL // 143: fn=  ADD, a=0x55555555, b=0x00000001, y=0x55555556
  0b010000 000  143 a=0x55555555, b=0x00000001, y=0x55555556
  -- 010000 LLL // 144: fn=  ADD, a=0x55555555, b=0x-0000001, y=0x55555554
  0b010000 000  144 a=0x55555555, b=0x-0000001, y=0x55555554
  -- 010000 LLH // 145: fn=  ADD, a=0x55555555, b=0xaaaaaaaa, y=0xffffffff
  0b010000 001  145 a=0x55555555, b=0xaaaaaaaa, y=0xffffffff
  -- 010000 LHH // 146: fn=  ADD, a=0x55555555, b=0x55555555, y=0xaaaaaaaa
  0b010000 011  146 a=0x55555555, b=0x55555555, y=0xaaaaaaaa
  -- 010001 HLL // 147: fn=  SUB, a=0x00000000, b=0x00000000, y=0x00000000
  0b010001 100  147 a=0x00000000, b=0x00000000, y=0x00000000
  -- 010001 LLH // 148: fn=  SUB, a=0x00000000, b=0x00000001, y=0xffffffff
  0b010001 001  148 a=0x00000000, b=0x00000001, y=0xffffffff
  -- 010001 LLL // 149: fn=  SUB, a=0x00000000, b=0x-0000001, y=0x00000001
  0b010001 000  149 a=0x00000000, b=0x-0000001, y=0x00000001
  -- 010001 LLL // 150: fn=  SUB, a=0x00000000, b=0xaaaaaaaa, y=0x55555556
  0b010001 000  150 a=0x00000000, b=0xaaaaaaaa, y=0x55555556
  -- 010001 LLH // 151: fn=  SUB, a=0x00000000, b=0x55555555, y=0xaaaaaaab
  0b010001 001  151 a=0x00000000, b=0x55555555, y=0xaaaaaaab
  -- 010001 LLL // 152: fn=  SUB, a=0x00000001, b=0x00000000, y=0x00000001
  0b010001 000  152 a=0x00000001, b=0x00000000, y=0x00000001
  -- 010001 HLL // 153: fn=  SUB, a=0x00000001, b=0x00000001, y=0x00000000
  0b010001 100  153 a=0x00000001, b=0x00000001, y=0x00000000
  -- 010001 LLL // 154: fn=  SUB, a=0x00000001, b=0x-0000001, y=0x00000002
  0b010001 000  154 a=0x00000001, b=0x-0000001, y=0x00000002
  -- 010001 LLL // 155: fn=  SUB, a=0x00000001, b=0xaaaaaaaa, y=0x55555557
  0b010001 000  155 a=0x00000001, b=0xaaaaaaaa, y=0x55555557
  -- 010001 LLH // 156: fn=  SUB, a=0x00000001, b=0x55555555, y=0xaaaaaaac
  0b010001 001  156 a=0x00000001, b=0x55555555, y=0xaaaaaaac
  -- 010001 LLH // 157: fn=  SUB, a=0x-0000001, b=0x00000000, y=0xffffffff
  -- 0b010001 001  158 a=0x-0000001, b=0x00000001, y=0xfffffffe
  -- 010001 HLL  159 a=0x-0000001, b=0x-0000001, y=0x00000000
  -- 010001 LLL  160 a=0x-0000001, b=0xaaaaaaaa, y=0x55555555
  -- 010001 LLH  161 a=0x-0000001, b=0x55555555, y=0xaaaaaaaa
  -- 010001 LLH  162 a=0xaaaaaaaa, b=0x00000000, y=0xaaaaaaaa
  -- 010001 LLH  163 a=0xaaaaaaaa, b=0x00000001, y=0xaaaaaaa9
  -- 010001 LLH  164 a=0xaaaaaaaa, b=0x-0000001, y=0xaaaaaaab
  -- 010001 HLL  165 a=0xaaaaaaaa, b=0xaaaaaaaa, y=0x00000000
  -- 010001 LHL  166 a=0xaaaaaaaa, b=0x55555555, y=0x55555555
  -- 010001 LLL  167 a=0x55555555, b=0x00000000, y=0x55555555
  -- 010001 LLL  168 a=0x55555555, b=0x00000001, y=0x55555554
  -- 010001 LLL  169 a=0x55555555, b=0x-0000001, y=0x55555556
  -- 010001 LHH  170 a=0x55555555, b=0xaaaaaaaa, y=0xaaaaaaab
  -- 010001 HLL  171 a=0x55555555, b=0x55555555, y=0x00000000
  -- 000011 LLL  172 a=0x00000005, b=0xdeadbeef, y=0x00000000
  -- 000101 LLL  173 a=0x00000005, b=0xdeadbeef, y=0x00000000
  -- 000111 LLL  174 a=0x00000005, b=0xdeadbeef, y=0x00000000
  -- 000011 HLL  175 a=0x12345678, b=0x12345678, y=0x00000001
  -- 000101 HLL  176 a=0x12345678, b=0x12345678, y=0x00000000
  -- 000111 HLL  177 a=0x12345678, b=0x12345678, y=0x00000001
  -- 000011 LHL  178 a=0x80000000, b=0x00000001, y=0x00000000
  -- 000101 LHL  179 a=0x80000000, b=0x00000001, y=0x00000001
  -- 000111 LHL  180 a=0x80000000, b=0x00000001, y=0x00000001
  -- 000011 LLH  181 a=0xdeadbeef, b=0x00000005, y=0x00000000
  -- 000101 LLH  182 a=0xdeadbeef, b=0x00000005, y=0x00000001
  -- 000111 LLH  183 a=0xdeadbeef, b=0x00000005, y=0x00000001
  -- 000011 LHH  184 a=0x7fffffff, b=0xffffffff, y=0x00000000
  -- 000101 LHH  185 a=0x7fffffff, b=0xffffffff, y=0x00000000
  -- 000111 LHH  186 a=0x7fffffff, b=0xffffffff, y=0x00000000
  return ()
  -}



-- alu_test =
--   [ alu 0b100000 0b11111111000000001111111100000000 0b11111111111111110000000000000000 ==
--     (0b00000000000000000000000000000000, 0, 0, 1)
--   , alu 0b100000 0b11111111000000001111111100000000 0b11111111111111110000000000000000 ==
--     (0b00000000000000000000000000000000, 0, 0, 1)
--   ]

  
