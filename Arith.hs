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

module Arith where

import           Prelude hiding ((!!), map)
import           CLaSH.Prelude
import           CLaSH.Sized.Internal.BitVector
import CLaSH.Sized.Vector
import qualified CLaSH.Sized.Vector as CSV
import qualified CLaSH.Sized.Internal.BitVector as B
import qualified Data.List as DL
import CLaSH.Signal.Internal
import CLaSH.Signal.Explicit
import Types

reduceNor :: Word32 -> Bit
reduceNor = complement . reduceOr

zipXor32 xs afn = v2bv $ map (xor afn) (bv2v xs)

outV :: Bit -> Bit -> Bit -> Bit
outV a xb s = part1 .|. part2
  where notA = complement a
        notXB = complement xb
        notS = complement s
        part1 = complement $ notA .|. notXB .|. s
        part2 = complement $ a .|. xb .|. notS

arith (afn, a, b) = Arith s z v n
  where
    xb = zipXor32 b afn
    s = case afn of
      0 -> a + b --adder32 a b afn
      1 -> a - b --adder32 a (complement b) afn
    z = reduceNor s
    v = outV (a ! 31) (xb ! 31) (s ! 31)
    n = s ! 31

-- tests ------------------------------------------------------------------

arithTestOne testNum afn a b expect =
  let pass = expect == arith (afn, a, b)
  in if pass
     then return () --print (testNum, "PASSES")
     else do putStrLn $ show testNum DL.++ ": Fails."
             putStrLn $ "AFN         : " DL.++ (show afn)
             putStrLn $ "A           : " DL.++ (show a) 
             putStrLn $ "B           : " DL.++ (show b)
             putStrLn $ "---------------------------------"
             putStrLn $ "EXPECTED    : " DL.++ (show expect)
             putStrLn $ "     GOT    : " DL.++ (show $ arith (afn, a, b))
             putStrLn $ "              " DL.++ [if x then ' ' else '^'
                     | x <- Prelude.zipWith (==) (show expect) (show $ arith (afn, a, b))]

topEntity = arith
  
testInput :: Signal (Bit, Word32, Word32)
testInput = stimuliGenerator $(v [ (0, 0x00000000, 0x00000000) :: (Bit, Word32, Word32)  -- (Arith 0x00000000 1 0 0)
                                 , (0, 0x00000000, 0x00000001) -- (Arith 0x00000001 0 0 0)
                                 , (0, 0x00000000, 0xFFFFFFFF) -- (Arith 0xFFFFFFFF 0 0 1)
                                 , (0, 0x00000000, 0xAAAAAAAA) -- (Arith 0xAAAAAAAA 0 0 1)
                                 , (0, 0x00000000, 0x55555555) -- (Arith 0x55555555 0 0 0)
                                 , (0, 0x00000001, 0x00000000) -- (Arith 0x00000001 0 0 0)
                                 , (0, 0x00000001, 0x00000001) -- (Arith 0x00000002 0 0 0)
                                 , (0, 0x00000001, 0xFFFFFFFF) -- (Arith 0x00000000 1 0 0)
                                 , (0, 0x00000001, 0xAAAAAAAA) -- (Arith 0xAAAAAAAB 0 0 1)
                                 , (0, 0x00000001, 0x55555555) -- (Arith 0x55555556 0 0 0)
                                 , (0, 0xFFFFFFFF, 0x00000000) -- (Arith 0xFFFFFFFF 0 0 1)
                                 , (0, 0xFFFFFFFF, 0x00000001) -- (Arith 0x00000000 1 0 0)
                                 , (0, 0xFFFFFFFF, 0xFFFFFFFF) -- (Arith 0xFFFFFFFE 0 0 1)
                                 , (0, 0xFFFFFFFF, 0xAAAAAAAA) -- (Arith 0xAAAAAAA9 0 0 1)
                                 , (0, 0xFFFFFFFF, 0x55555555) -- (Arith 0x55555554 0 0 0)
                                 , (0, 0xAAAAAAAA, 0x00000000) -- (Arith 0xAAAAAAAA 0 0 1)
                                 , (0, 0xAAAAAAAA, 0x00000001) -- (Arith 0xAAAAAAAB 0 0 1)
                                 , (0, 0xAAAAAAAA, 0xFFFFFFFF) -- (Arith 0xAAAAAAA9 0 0 1)
                                 , (0, 0xAAAAAAAA, 0xAAAAAAAA) -- (Arith 0x55555554 0 1 0)
                                 , (0, 0xAAAAAAAA, 0x55555555) -- (Arith 0xFFFFFFFF 0 0 1)
                                 , (0, 0x55555555, 0x00000000) -- (Arith 0x55555555 0 0 0)
                                 , (0, 0x55555555, 0x00000001) -- (Arith 0x55555556 0 0 0)
                                 , (0, 0x55555555, 0xFFFFFFFF) -- (Arith 0x55555554 0 0 0)
                                 , (0, 0x55555555, 0xAAAAAAAA) -- (Arith 0xFFFFFFFF 0 0 1)
                                 , (0, 0x55555555, 0x55555555) -- (Arith 0xAAAAAAAA 0 1 1)
                                 , (1, 0x00000000, 0x00000000) -- (Arith 0x00000000 1 0 0)
                                 , (1, 0x00000000, 0x00000001) -- (Arith 0xFFFFFFFF 0 0 1)
                                 , (1, 0x00000000, 0xFFFFFFFF) -- (Arith 0x00000001 0 0 0)
                                 , (1, 0x00000000, 0xAAAAAAAA) -- (Arith 0x55555556 0 0 0)
                                 , (1, 0x00000000, 0x55555555) -- (Arith 0xAAAAAAAB 0 0 1)
                                 , (1, 0x00000001, 0x00000000) -- (Arith 0x00000001 0 0 0)
                                 , (1, 0x00000001, 0x00000001) -- (Arith 0x00000000 1 0 0)
                                 , (1, 0x00000001, 0xFFFFFFFF) -- (Arith 0x00000002 0 0 0)
                                 , (1, 0x00000001, 0xAAAAAAAA) -- (Arith 0x55555557 0 0 0)
                                 , (1, 0x00000001, 0x55555555) -- (Arith 0xAAAAAAAC 0 0 1)
                                 , (1, 0xFFFFFFFF, 0x00000000) -- (Arith 0xFFFFFFFF 0 0 1)
                                 , (1, 0xFFFFFFFF, 0x00000001) -- (Arith 0xFFFFFFFE 0 0 1)
                                 , (1, 0xFFFFFFFF, 0xFFFFFFFF) -- (Arith 0x00000000 1 0 0)
                                 , (1, 0xFFFFFFFF, 0xAAAAAAAA) -- (Arith 0x55555555 0 0 0)
                                 , (1, 0xFFFFFFFF, 0x55555555) -- (Arith 0xAAAAAAAA 0 0 1)
                                 , (1, 0xAAAAAAAA, 0x00000000) -- (Arith 0xAAAAAAAA 0 0 1)
                                 , (1, 0xAAAAAAAA, 0x00000001) -- (Arith 0xAAAAAAA9 0 0 1)
                                 , (1, 0xAAAAAAAA, 0xFFFFFFFF) -- (Arith 0xAAAAAAAB 0 0 1)
                                 , (1, 0xAAAAAAAA, 0xAAAAAAAA) -- (Arith 0x00000000 1 0 0)
                                 , (1, 0xAAAAAAAA, 0x55555555) -- (Arith 0x55555555 0 1 0)
                                 , (1, 0x55555555, 0x00000000) -- (Arith 0x55555555 0 0 0)
                                 , (1, 0x55555555, 0x00000001) -- (Arith 0x55555554 0 0 0)
                                 , (1, 0x55555555, 0xFFFFFFFF) -- (Arith 0x55555556 0 0 0)
                                 , (1, 0x55555555, 0xAAAAAAAA) -- (Arith 0xAAAAAAAB 0 1 1)
                                 , (1, 0x55555555, 0x55555555) -- (Arith 0x00000000 1 0 0)
                                 , (1, 0x7FFFFFFF, 0xFFFFFFFF) -- (Arith 0x80000000 0 1 1)
                                 , (1, 0x3FFFFFFF, 0xFFFFFFFF) -- (Arith 0x40000000 0 0 0)
                                 , (1, 0x1FFFFFFF, 0xFFFFFFFF) -- (Arith 0x20000000 0 0 0)
                                 , (1, 0x0FFFFFFF, 0xFFFFFFFF) -- (Arith 0x10000000 0 0 0)
                                 , (1, 0x07FFFFFF, 0xFFFFFFFF) -- (Arith 0x08000000 0 0 0)
                                 , (1, 0x03FFFFFF, 0xFFFFFFFF) -- (Arith 0x04000000 0 0 0)
                                 , (1, 0x01FFFFFF, 0xFFFFFFFF) -- (Arith 0x02000000 0 0 0)
                                 , (1, 0x00FFFFFF, 0xFFFFFFFF) -- (Arith 0x01000000 0 0 0)
                                 , (1, 0x007FFFFF, 0xFFFFFFFF) -- (Arith 0x00800000 0 0 0)
                                 , (1, 0x003FFFFF, 0xFFFFFFFF) -- (Arith 0x00400000 0 0 0)
                                 , (1, 0x001FFFFF, 0xFFFFFFFF) -- (Arith 0x00200000 0 0 0)
                                 , (1, 0x000FFFFF, 0xFFFFFFFF) -- (Arith 0x00100000 0 0 0)
                                 , (1, 0x0007FFFF, 0xFFFFFFFF) -- (Arith 0x00080000 0 0 0)
                                 , (1, 0x0003FFFF, 0xFFFFFFFF) -- (Arith 0x00040000 0 0 0)
                                 , (1, 0x0001FFFF, 0xFFFFFFFF) -- (Arith 0x00020000 0 0 0)
                                 , (1, 0x0000FFFF, 0xFFFFFFFF) -- (Arith 0x00010000 0 0 0)
                                 , (1, 0x00007FFF, 0xFFFFFFFF) -- (Arith 0x00008000 0 0 0)
                                 , (1, 0x00003FFF, 0xFFFFFFFF) -- (Arith 0x00004000 0 0 0)
                                 , (1, 0x00001FFF, 0xFFFFFFFF) -- (Arith 0x00002000 0 0 0)
                                 , (1, 0x00000FFF, 0xFFFFFFFF) -- (Arith 0x00001000 0 0 0)
                                 , (1, 0x000007FF, 0xFFFFFFFF) -- (Arith 0x00000800 0 0 0)
                                 , (1, 0x000003FF, 0xFFFFFFFF) -- (Arith 0x00000400 0 0 0)
                                 , (1, 0x000001FF, 0xFFFFFFFF) -- (Arith 0x00000200 0 0 0)
                                 , (1, 0x000000FF, 0xFFFFFFFF) -- (Arith 0x00000100 0 0 0)
                                 , (1, 0x0000007F, 0xFFFFFFFF) -- (Arith 0x00000080 0 0 0)
                                 , (1, 0x0000003F, 0xFFFFFFFF) -- (Arith 0x00000040 0 0 0)
                                 , (1, 0x0000001F, 0xFFFFFFFF) -- (Arith 0x00000020 0 0 0)
                                 , (1, 0x0000000F, 0xFFFFFFFF) -- (Arith 0x00000010 0 0 0)
                                 , (1, 0x00000007, 0xFFFFFFFF) -- (Arith 0x00000008 0 0 0)
                                 , (1, 0x00000003, 0xFFFFFFFF) -- (Arith 0x00000004 0 0 0)
                                 , (1, 0x00000001, 0xFFFFFFFF) -- (Arith 0x00000002 0 0 0)
                                 , (1, 0x00000000, 0xFFFFFFFF) -- (Arith 0x00000001 0 0 0)
                                 ])
  
expectedOutput :: Signal (BitVector 32, BitVector 1, BitVector 1, BitVector 1) -> Signal Bool
expectedOutput = outputVerifier $(v [ (0x00000000, 1, 0, 0) :: (Word32, Bit, Bit, Bit)
                                    , (0x00000001, 0, 0, 0)
                                    , (0xFFFFFFFF, 0, 0, 1)
                                    , (0xAAAAAAAA, 0, 0, 1)
                                    , (0x55555555, 0, 0, 0)
                                    , (0x00000001, 0, 0, 0) -- , (0, 0x00000001, 0x00000000) 
                                    , (0x00000002, 0, 0, 0)
                                    , (0x00000000, 1, 0, 0)
                                    , (0xAAAAAAAB, 0, 0, 1)
                                    , (0x55555556, 0, 0, 0)
                                    , (0xFFFFFFFF, 0, 0, 1)
                                    , (0x00000000, 1, 0, 0)
                                    , (0xFFFFFFFE, 0, 0, 1)
                                    , (0xAAAAAAA9, 0, 0, 1)
                                    , (0x55555554, 0, 0, 0)
                                    , (0xAAAAAAAA, 0, 0, 1)
                                    , (0xAAAAAAAB, 0, 0, 1)
                                    , (0xAAAAAAA9, 0, 0, 1)
                                    , (0x55555554, 0, 1, 0)
                                    , (0xFFFFFFFF, 0, 0, 1)
                                    , (0x55555555, 0, 0, 0)
                                    , (0x55555556, 0, 0, 0)
                                    , (0x55555554, 0, 0, 0)
                                    , (0xFFFFFFFF, 0, 0, 1)
                                    , (0xAAAAAAAA, 0, 1, 1)
                                    , (0x00000000, 1, 0, 0)
                                    , (0xFFFFFFFF, 0, 0, 1)
                                    , (0x00000001, 0, 0, 0)
                                    , (0x55555556, 0, 0, 0)
                                    , (0xAAAAAAAB, 0, 0, 1)
                                    , (0x00000001, 0, 0, 0)
                                    , (0x00000000, 1, 0, 0)
                                    , (0x00000002, 0, 0, 0)
                                    , (0x55555557, 0, 0, 0)
                                    , (0xAAAAAAAC, 0, 0, 1)
                                    , (0xFFFFFFFF, 0, 0, 1)
                                    , (0xFFFFFFFE, 0, 0, 1)
                                    , (0x00000000, 1, 0, 0)
                                    , (0x55555555, 0, 0, 0)
                                    , (0xAAAAAAAA, 0, 0, 1)
                                    , (0xAAAAAAAA, 0, 0, 1)
                                    , (0xAAAAAAA9, 0, 0, 1)
                                    , (0xAAAAAAAB, 0, 0, 1)
                                    , (0x00000000, 1, 0, 0)
                                    , (0x55555555, 0, 1, 0)
                                    , (0x55555555, 0, 0, 0)
                                    , (0x55555554, 0, 0, 0)
                                    , (0x55555556, 0, 0, 0)
                                    , (0xAAAAAAAB, 0, 1, 1)
                                    , (0x00000000, 1, 0, 0)
                                    , (0x80000000, 0, 1, 1)
                                    , (0x40000000, 0, 0, 0)
                                    , (0x20000000, 0, 0, 0)
                                    , (0x10000000, 0, 0, 0)
                                    , (0x08000000, 0, 0, 0)
                                    , (0x04000000, 0, 0, 0)
                                    , (0x02000000, 0, 0, 0)
                                    , (0x01000000, 0, 0, 0)
                                    , (0x00800000, 0, 0, 0)
                                    , (0x00400000, 0, 0, 0)
                                    , (0x00200000, 0, 0, 0)
                                    , (0x00100000, 0, 0, 0)
                                    , (0x00080000, 0, 0, 0)
                                    , (0x00040000, 0, 0, 0)
                                    , (0x00020000, 0, 0, 0)
                                    , (0x00010000, 0, 0, 0)
                                    , (0x00008000, 0, 0, 0)
                                    , (0x00004000, 0, 0, 0)
                                    , (0x00002000, 0, 0, 0)
                                    , (0x00001000, 0, 0, 0)
                                    , (0x00000800, 0, 0, 0)
                                    , (0x00000400, 0, 0, 0)
                                    , (0x00000200, 0, 0, 0)
                                    , (0x00000100, 0, 0, 0)
                                    , (0x00000080, 0, 0, 0)
                                    , (0x00000040, 0, 0, 0)
                                    , (0x00000020, 0, 0, 0)
                                    , (0x00000010, 0, 0, 0)
                                    , (0x00000008, 0, 0, 0)
                                    , (0x00000004, 0, 0, 0)
                                    , (0x00000002, 0, 0, 0)
                                    , (0x00000001, 0, 0, 0)
                                    ])

arithTests = do
  arithTestOne 1 0 0x00000000 0x00000000 (Arith 0x00000000 1 0 0)
  arithTestOne 2 0 0x00000000 0x00000001 (Arith 0x00000001 0 0 0)
  arithTestOne 3 0 0x00000000 0xFFFFFFFF (Arith 0xFFFFFFFF 0 0 1)
  arithTestOne 4 0 0x00000000 0xAAAAAAAA (Arith 0xAAAAAAAA 0 0 1)
  arithTestOne 5 0 0x00000000 0x55555555 (Arith 0x55555555 0 0 0)
  arithTestOne 6 0 0x00000001 0x00000000 (Arith 0x00000001 0 0 0)
  arithTestOne 7 0 0x00000001 0x00000001 (Arith 0x00000002 0 0 0)
  arithTestOne 8 0 0x00000001 0xFFFFFFFF (Arith 0x00000000 1 0 0)
  arithTestOne 9 0 0x00000001 0xAAAAAAAA (Arith 0xAAAAAAAB 0 0 1)
  arithTestOne 10 0 0x00000001 0x55555555 (Arith 0x55555556 0 0 0)
  arithTestOne 11 0 0xFFFFFFFF 0x00000000 (Arith 0xFFFFFFFF 0 0 1)
  arithTestOne 12 0 0xFFFFFFFF 0x00000001 (Arith 0x00000000 1 0 0)
  arithTestOne 13 0 0xFFFFFFFF 0xFFFFFFFF (Arith 0xFFFFFFFE 0 0 1)
  arithTestOne 14 0 0xFFFFFFFF 0xAAAAAAAA (Arith 0xAAAAAAA9 0 0 1)
  arithTestOne 15 0 0xFFFFFFFF 0x55555555 (Arith 0x55555554 0 0 0)
  arithTestOne 16 0 0xAAAAAAAA 0x00000000 (Arith 0xAAAAAAAA 0 0 1)
  arithTestOne 17 0 0xAAAAAAAA 0x00000001 (Arith 0xAAAAAAAB 0 0 1)
  arithTestOne 18 0 0xAAAAAAAA 0xFFFFFFFF (Arith 0xAAAAAAA9 0 0 1)
  arithTestOne 19 0 0xAAAAAAAA 0xAAAAAAAA (Arith 0x55555554 0 1 0)
  arithTestOne 20 0 0xAAAAAAAA 0x55555555 (Arith 0xFFFFFFFF 0 0 1)
  arithTestOne 21 0 0x55555555 0x00000000 (Arith 0x55555555 0 0 0)
  arithTestOne 22 0 0x55555555 0x00000001 (Arith 0x55555556 0 0 0)
  arithTestOne 23 0 0x55555555 0xFFFFFFFF (Arith 0x55555554 0 0 0)
  arithTestOne 24 0 0x55555555 0xAAAAAAAA (Arith 0xFFFFFFFF 0 0 1)
  arithTestOne 25 0 0x55555555 0x55555555 (Arith 0xAAAAAAAA 0 1 1)
  arithTestOne 26 1 0x00000000 0x00000000 (Arith 0x00000000 1 0 0)
  arithTestOne 27 1 0x00000000 0x00000001 (Arith 0xFFFFFFFF 0 0 1)
  arithTestOne 28 1 0x00000000 0xFFFFFFFF (Arith 0x00000001 0 0 0)
  arithTestOne 29 1 0x00000000 0xAAAAAAAA (Arith 0x55555556 0 0 0)
  arithTestOne 30 1 0x00000000 0x55555555 (Arith 0xAAAAAAAB 0 0 1)
  arithTestOne 31 1 0x00000001 0x00000000 (Arith 0x00000001 0 0 0)
  arithTestOne 32 1 0x00000001 0x00000001 (Arith 0x00000000 1 0 0)
  arithTestOne 33 1 0x00000001 0xFFFFFFFF (Arith 0x00000002 0 0 0)
  arithTestOne 34 1 0x00000001 0xAAAAAAAA (Arith 0x55555557 0 0 0)
  arithTestOne 35 1 0x00000001 0x55555555 (Arith 0xAAAAAAAC 0 0 1)
  arithTestOne 36 1 0xFFFFFFFF 0x00000000 (Arith 0xFFFFFFFF 0 0 1)
  arithTestOne 37 1 0xFFFFFFFF 0x00000001 (Arith 0xFFFFFFFE 0 0 1)
  arithTestOne 38 1 0xFFFFFFFF 0xFFFFFFFF (Arith 0x00000000 1 0 0)
  arithTestOne 39 1 0xFFFFFFFF 0xAAAAAAAA (Arith 0x55555555 0 0 0)
  arithTestOne 40 1 0xFFFFFFFF 0x55555555 (Arith 0xAAAAAAAA 0 0 1)
  arithTestOne 41 1 0xAAAAAAAA 0x00000000 (Arith 0xAAAAAAAA 0 0 1)
  arithTestOne 42 1 0xAAAAAAAA 0x00000001 (Arith 0xAAAAAAA9 0 0 1)
  arithTestOne 43 1 0xAAAAAAAA 0xFFFFFFFF (Arith 0xAAAAAAAB 0 0 1)
  arithTestOne 44 1 0xAAAAAAAA 0xAAAAAAAA (Arith 0x00000000 1 0 0)
  arithTestOne 45 1 0xAAAAAAAA 0x55555555 (Arith 0x55555555 0 1 0)
  arithTestOne 46 1 0x55555555 0x00000000 (Arith 0x55555555 0 0 0)
  arithTestOne 47 1 0x55555555 0x00000001 (Arith 0x55555554 0 0 0)
  arithTestOne 48 1 0x55555555 0xFFFFFFFF (Arith 0x55555556 0 0 0)
  arithTestOne 49 1 0x55555555 0xAAAAAAAA (Arith 0xAAAAAAAB 0 1 1)
  arithTestOne 50 1 0x55555555 0x55555555 (Arith 0x00000000 1 0 0)
  arithTestOne 51 1 0x7FFFFFFF 0xFFFFFFFF (Arith 0x80000000 0 1 1)
  arithTestOne 52 1 0x3FFFFFFF 0xFFFFFFFF (Arith 0x40000000 0 0 0)
  arithTestOne 53 1 0x1FFFFFFF 0xFFFFFFFF (Arith 0x20000000 0 0 0)
  arithTestOne 54 1 0x0FFFFFFF 0xFFFFFFFF (Arith 0x10000000 0 0 0)
  arithTestOne 55 1 0x07FFFFFF 0xFFFFFFFF (Arith 0x08000000 0 0 0)
  arithTestOne 56 1 0x03FFFFFF 0xFFFFFFFF (Arith 0x04000000 0 0 0)
  arithTestOne 57 1 0x01FFFFFF 0xFFFFFFFF (Arith 0x02000000 0 0 0)
  arithTestOne 58 1 0x00FFFFFF 0xFFFFFFFF (Arith 0x01000000 0 0 0)
  arithTestOne 59 1 0x007FFFFF 0xFFFFFFFF (Arith 0x00800000 0 0 0)
  arithTestOne 60 1 0x003FFFFF 0xFFFFFFFF (Arith 0x00400000 0 0 0)
  arithTestOne 61 1 0x001FFFFF 0xFFFFFFFF (Arith 0x00200000 0 0 0)
  arithTestOne 62 1 0x000FFFFF 0xFFFFFFFF (Arith 0x00100000 0 0 0)
  arithTestOne 63 1 0x0007FFFF 0xFFFFFFFF (Arith 0x00080000 0 0 0)
  arithTestOne 64 1 0x0003FFFF 0xFFFFFFFF (Arith 0x00040000 0 0 0)
  arithTestOne 65 1 0x0001FFFF 0xFFFFFFFF (Arith 0x00020000 0 0 0)
  arithTestOne 66 1 0x0000FFFF 0xFFFFFFFF (Arith 0x00010000 0 0 0)
  arithTestOne 67 1 0x00007FFF 0xFFFFFFFF (Arith 0x00008000 0 0 0)
  arithTestOne 68 1 0x00003FFF 0xFFFFFFFF (Arith 0x00004000 0 0 0)
  arithTestOne 69 1 0x00001FFF 0xFFFFFFFF (Arith 0x00002000 0 0 0)
  arithTestOne 70 1 0x00000FFF 0xFFFFFFFF (Arith 0x00001000 0 0 0)
  arithTestOne 71 1 0x000007FF 0xFFFFFFFF (Arith 0x00000800 0 0 0)
  arithTestOne 72 1 0x000003FF 0xFFFFFFFF (Arith 0x00000400 0 0 0)
  arithTestOne 73 1 0x000001FF 0xFFFFFFFF (Arith 0x00000200 0 0 0)
  arithTestOne 74 1 0x000000FF 0xFFFFFFFF (Arith 0x00000100 0 0 0)
  arithTestOne 75 1 0x0000007F 0xFFFFFFFF (Arith 0x00000080 0 0 0)
  arithTestOne 76 1 0x0000003F 0xFFFFFFFF (Arith 0x00000040 0 0 0)
  arithTestOne 77 1 0x0000001F 0xFFFFFFFF (Arith 0x00000020 0 0 0)
  arithTestOne 78 1 0x0000000F 0xFFFFFFFF (Arith 0x00000010 0 0 0)
  arithTestOne 79 1 0x00000007 0xFFFFFFFF (Arith 0x00000008 0 0 0)
  arithTestOne 80 1 0x00000003 0xFFFFFFFF (Arith 0x00000004 0 0 0)
  arithTestOne 81 1 0x00000001 0xFFFFFFFF (Arith 0x00000002 0 0 0)
  arithTestOne 82 1 0x00000000 0xFFFFFFFF (Arith 0x00000001 0 0 0)


-- Ripple Carry --------------------------------------------
adder1 :: Bit -> Bit -> Bit -> (Bit, Bit)
adder1 x y cin = let s = xor cin (xor x y)
                     cout = (x .&. y) .|. (cin .&. (xor x y))
                 in (s, cout)

adder2 :: BitVector 2 -> BitVector 2 -> Bit -> (BitVector 2, Bit)
adder2 xs ys cin = let (s1, cout1) = adder1 (xs ! 0) (ys ! 0) cin
                       (s2, cout2) = adder1 (xs ! 1) (ys ! 1) cout1
                   in (s2 B.++# s1, cout2)

adder4 :: BitVector 4 -> BitVector 4 -> Bit -> (BitVector 4, Bit)
adder4 xs ys cin = let (s1, cout1) = adder2 (slice d1 d0 xs) (slice d1 d0 ys) cin
                       (s2, cout2) = adder2 (slice d3 d2 xs) (slice d3 d2 ys) cout1
                   in (s2 B.++# s1, cout2)

adder8 :: BitVector 8 -> BitVector 8 -> Bit -> (BitVector 8, Bit)
adder8 xs ys cin = let (s1, cout1) = adder4 (slice d3 d0 xs) (slice d3 d0 ys) cin
                       (s2, cout2) = adder4 (slice d7 d4 xs) (slice d7 d4 ys) cout1
                   in (s2 B.++# s1, cout2)

adder16 :: BitVector 16 -> BitVector 16 -> Bit -> (BitVector 16, Bit)
adder16 xs ys cin = let (s1, cout1) = adder8 (slice d7 d0 xs) (slice d7 d0 ys) cin
                        (s2, cout2) = adder8 (slice d15 d8 xs) (slice d15 d8 ys) cout1
                    in (s2 B.++# s1, cout2)

adder32 :: Word32 -> Word32 -> Bit -> (Word32, Bit)
adder32 xs ys cin = let (s1, cout1) = adder16 (slice d15 d0 xs) (slice d15 d0 ys) cin
                        (s2, cout2) = adder16 (slice d31 d16 xs) (slice d31 d16 ys) cout1
                    in (s2 B.++# s1, cout2)

