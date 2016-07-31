{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE BinaryLiterals        #-}
{-# LANGUAGE DataKinds             #-}

module Bool where
import Prelude hiding ((!!))
import CLaSH.Prelude
import qualified CLaSH.Prelude as C
import CLaSH.Sized.Internal.BitVector
import Types

boolMap bfn x y = 
  case (x, y) of
    (1, 1) -> bfn ! 3
    (1, 0) -> bfn ! 2
    (0, 1) -> bfn ! 1
    (0, 0) -> bfn ! 0

bool :: (Word32, Word32, BitVector 4) -> Word32
bool (a, b, bfn) = v2bv $ C.zipWith (boolMap bfn) (bv2v b) (bv2v a)


testOneBool testNum bfn a b expected = do
  let result = bool (a, b, bfn)
  if result == expected
    then return ()
    else do let yap s x = putStrLn $ Prelude.concat [s, show x]
            putStrLn "------------------------------------------------------------"
            putStrLn "Fails"
            putStrLn ""

            yap "TestNum :         " testNum
            yap "a       :         " a
            yap "b       :         " b
            yap "bfn     :         " bfn
            yap "result  :         " result
            yap "expected:         " expected

boolTestClash = do
  testOneBool 1 0b0000 0xFF00FF00 0xFFFF0000 0x00000000
  testOneBool 2 0b0001 0xFF00FF00 0xFFFF0000 0x000000FF
  testOneBool 3 0b0010 0xFF00FF00 0xFFFF0000 0x0000FF00
  testOneBool 4 0b0011 0xFF00FF00 0xFFFF0000 0x0000FFFF
  testOneBool 5 0b0100 0xFF00FF00 0xFFFF0000 0x00FF0000
  testOneBool 6 0b0101 0xFF00FF00 0xFFFF0000 0x00FF00FF
  testOneBool 7 0b0110 0xFF00FF00 0xFFFF0000 0x00FFFF00
  testOneBool 8 0b0111 0xFF00FF00 0xFFFF0000 0x00FFFFFF
  testOneBool 9 0b1000 0xFF00FF00 0xFFFF0000 0xFF000000
  testOneBool 10 0b1001 0xFF00FF00 0xFFFF0000 0xFF0000FF
  testOneBool 11 0b1010 0xFF00FF00 0xFFFF0000 0xFF00FF00
  testOneBool 12 0b1011 0xFF00FF00 0xFFFF0000 0xFF00FFFF
  testOneBool 13 0b1100 0xFF00FF00 0xFFFF0000 0xFFFF0000
  testOneBool 14 0b1101 0xFF00FF00 0xFFFF0000 0xFFFF00FF
  testOneBool 15 0b1110 0xFF00FF00 0xFFFF0000 0xFFFFFF00
  testOneBool 16 0b1111 0xFF00FF00 0xFFFF0000 0xFFFFFFFF


  
