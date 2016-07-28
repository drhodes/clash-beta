{-# LANGUAGE BinaryLiterals        #-}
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

module Compare where
import Prelude hiding ((!!))
import CLaSH.Prelude
import CLaSH.Sized.Internal.BitVector

topEntity = cmp


cmp :: BitVector 2 -> Bit -> Bit -> Bit -> BitVector 32
cmp cfn z v n =
  let pad x = (0 :: BitVector 31) ++# x
  in case cfn of
    0 -> 1
    1 -> pad z
    2 -> pad (n `xor` v)
    3 -> pad $ or# z (n `xor` v)

test_cmp testNum cfn z v n expected = do
  print (testNum, if cmp cfn z v n == expected
                  then "passes"
                  else show $ cmp cfn z v n)

-- cmp_test :: IO ()
cmp_test = do
  -- 01 000 LLLLLLLLLLLLLLLLLLLLLLLLLLLLLLLL //  1: cfn=CMPEQ, z=0, v=0, n=0, y=0
  test_cmp 1 01 0 0 0 0
  -- 10 000 LLLLLLLLLLLLLLLLLLLLLLLLLLLLLLLL //  2: cfn=CMPLT, z=0, v=0, n=0, y=0
  test_cmp 2 10 0 0 0 0
  -- 11 000 LLLLLLLLLLLLLLLLLLLLLLLLLLLLLLLL //  3: cfn=CMPLE, z=0, v=0, n=0, y=0
  test_cmp 3 11 0 0 0 0
  -- 01 001 LLLLLLLLLLLLLLLLLLLLLLLLLLLLLLLL //  4: cfn=CMPEQ, z=0, v=0, n=1, y=0
  test_cmp 4 01 0 0 1 0
  -- 10 001 LLLLLLLLLLLLLLLLLLLLLLLLLLLLLLLH //  5: cfn=CMPLT, z=0, v=0, n=1, y=1
  test_cmp 5 10 0 0 1 1
  -- 11 001 LLLLLLLLLLLLLLLLLLLLLLLLLLLLLLLH //  6: cfn=CMPLE, z=0, v=0, n=1, y=1
  test_cmp 6 11 0 0 1 1
  -- 01 010 LLLLLLLLLLLLLLLLLLLLLLLLLLLLLLLL //  7: cfn=CMPEQ, z=0, v=1, n=0, y=0
  test_cmp 7 01 0 1 0 0
  -- 10 010 LLLLLLLLLLLLLLLLLLLLLLLLLLLLLLLH //  8: cfn=CMPLT, z=0, v=1, n=0, y=1
  test_cmp 8 10 0 1 0 1
  -- 11 010 LLLLLLLLLLLLLLLLLLLLLLLLLLLLLLLH //  9: cfn=CMPLE, z=0, v=1, n=0, y=1
  test_cmp 9 11 0 1 0 1
  -- 01 011 LLLLLLLLLLLLLLLLLLLLLLLLLLLLLLLL // 10: cfn=CMPEQ, z=0, v=1, n=1, y=0
  test_cmp 10 01 0 1 1 0
  -- 10 011 LLLLLLLLLLLLLLLLLLLLLLLLLLLLLLLL // 11: cfn=CMPLT, z=0, v=1, n=1, y=0
  test_cmp 11 10 0 1 1 0
  -- 11 011 LLLLLLLLLLLLLLLLLLLLLLLLLLLLLLLL // 12: cfn=CMPLE, z=0, v=1, n=1, y=0
  test_cmp 12 11 0 1 1 0
  -- 01 100 LLLLLLLLLLLLLLLLLLLLLLLLLLLLLLLH // 13: cfn=CMPEQ, z=1, v=0, n=0, y=1
  test_cmp 13 01 1 0 0 1
  -- 10 100 LLLLLLLLLLLLLLLLLLLLLLLLLLLLLLLL // 14: cfn=CMPLT, z=1, v=0, n=0, y=0
  test_cmp 14 10 1 0 0 0
  -- 11 100 LLLLLLLLLLLLLLLLLLLLLLLLLLLLLLLH // 15: cfn=CMPLE, z=1, v=0, n=0, y=1
  test_cmp 15 11 1 0 0 1
  -- 01 101 LLLLLLLLLLLLLLLLLLLLLLLLLLLLLLLH // 16: cfn=CMPEQ, z=1, v=0, n=1, y=1
  test_cmp 16 01 1 0 1 1
  -- 10 101 LLLLLLLLLLLLLLLLLLLLLLLLLLLLLLLH // 17: fn=CMPLT, z=1, v=0, n=1, y=1
  test_cmp 17 10 1 0 1 1
  -- 11 101 LLLLLLLLLLLLLLLLLLLLLLLLLLLLLLLH // 18: fn=CMPLE, z=1, v=0, n=1, y=1
  test_cmp 18 11 1 0 1 1
  -- 01 110 LLLLLLLLLLLLLLLLLLLLLLLLLLLLLLLH // 19: fn=CMPEQ, z=1, v=1, n=0, y=1
  test_cmp 19 01 1 1 0 1
  -- 10 110 LLLLLLLLLLLLLLLLLLLLLLLLLLLLLLLH // 20: fn=CMPLT, z=1, v=1, n=0, y=1
  test_cmp 20 10 1 1 0 1
  -- 11 110 LLLLLLLLLLLLLLLLLLLLLLLLLLLLLLLH // 21: fn=CMPLE, z=1, v=1, n=0, y=1
  test_cmp 21 11 1 1 0 1




















-- -}

 
