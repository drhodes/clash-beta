{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE TypeSynonymInstances #-}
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
{-# LANGUAGE DeriveAnyClass        #-}

module ProgramCounter where
import           CLaSH.Prelude
import           CLaSH.Signal.Internal
import qualified CLaSH.Sized.BitVector as CSB
import           CLaSH.Sized.Vector
import qualified CLaSH.Sized.Vector as CSV
import           Data.Bits
import qualified Data.List as DL
import qualified Shift
import           Text.Printf
import           Types
import           Control.Monad.State
import           Control.Monad
import qualified Arith
import Debug.Trace


debug' = True

tr msg x = if debug' == True
           then let pad = DL.take 19 $ msg DL.++ ("                      ")
                in trace (DL.concat [pad, "]", show x]) x
           else x
trig msg x = if debug' == True
             then trace msg x
             else x

programCounter :: (Bit, BitVector 3, BitVector 16, Word32) -> State PcRegister (Word32, Word32, Word32)
programCounter (reset, pcsel, idata, jt) = do
  rawPC <- liftM (tr "rawPC") get
  let twoZeroBits = 0 :: BitVector 2
  
  let pcMux = tr "pcMux" $ case pcsel of
        0 -> pcInc
        1 -> pcOffset
        2 -> pcMux2
        3 -> 0x80000004
        4 -> 0x80000008
        _ -> 0xC0DE0100

      resetMux = tr "resetMux" $ if reset == 1 then 0x80000000 else pcMux
      pcA      = tr "pcA"      $ rawPC + 4
      pc       = tr "pc"       $ (slice d31 d2 rawPC ++# twoZeroBits)
      jta      = tr "jta"      $ if pc!31 == 1 then jt!31 else 0
      pcMux2   = tr "pcMux2"   $ jta   ++# slice d30 d2 jt  ++# twoZeroBits
      pcInc    = tr "pcInc"    $ pc!31 ++# slice d30 d2 pcA ++# twoZeroBits
      boa      = tr "boa"      $ pcA + (sxt4 idata)
      pcOffset = tr "pcOffset" $ pc!31 ++# (slice d30 d0 boa)
  
  put resetMux
  let line = "-------------------------------------------------------"
  return $  (pc, pcInc, pcOffset)
  
sxt s = Shift.shftRA (shiftL s 16) 16

sxt4 idata = let top15 = if msb idata == 1 then -1 else 0 :: BitVector 15
             in top15 ++# slice d14 d0 idata ++# (0 :: BitVector 2)
  
programCounterS :: Signal (Bit, BitVector 3, BitVector 16, Word32) -> Signal (Word32, Word32, Word32)
programCounterS = asStateM programCounter 0x80000000

zxcv :: Bit -> Bit
zxcv x = complement x

-----------------------------------------------------------------------------
-- Haskell Testing

testInputH = [ (1, 3, 0xFFFF, 0x00000000) -- 1
             , (1, 3, 0xFFFF, 0x00000000) -- 2 
             , (1, 4, 0x0000, 0x00000000) -- 3
             , (0, 4, 0xFFFE, 0x00000000) -- 4
             , (0, 3, 0x7FFF, 0x00000000) -- 5
             , (0, 2, 0x0000, 0xFFFFFFF0) -- 6
             , (0, 0, 0xFFFF, 0x00000000) -- 7
             , (0, 0, 0xFFFE, 0x00000000) -- 8
             , (0, 0, 0xFFFD, 0x00000000) -- 9
             , (0, 0, 0xFFFC, 0x00000000) -- 10
             , (0, 2, 0x8000, 0x7FFFFFFF) -- 11
             , (0, 2, 0xFFF7, 0x87654321) -- 12
             , (0, 2, 0x0000, 0x00000004) -- 13
             , (0, 0, 0x0000, 0x00000000) -- 14
             , (0, 0, 0x0000, 0x00000000) -- 15
             , (0, 0, 0x0000, 0x00000000) -- 16
             , (0, 1, 0x0002, 0x000000F0) -- 17
             , (0, 0, 0x0000, 0x00000000) -- 18
             , (0, 2, 0x0000, 0x0000003C) -- 19
             , (0, 0, 0x0000, 0x00000000) -- 20
             , (0, 2, 0x0000, 0x0000007C) -- 21
             , (0, 0, 0x0000, 0x00000000) -- 22
             , (0, 2, 0x0000, 0x0000FFFC) -- 23
             , (0, 0, 0x0000, 0x00000000) -- 24
             , (0, 2, 0x0000, 0x00FFFFFC) -- 25
             , (0, 0, 0x0000, 0x00000000) -- 26
             , (0, 2, 0x0000, 0x7FFFFFFC) -- 27
             , (0, 0, 0xFFFE, 0x00000000) -- 28
             ]

-- clash waits until the rising edge to emit the value.

testOutputH = [ (0x80000000, 0x80000004, 0x80000000) 
              , (0x80000000, 0x80000004, 0x80000000) 
              , (0x80000000, 0x80000004, 0x80000004) 
              , (0x80000008, 0x8000000C, 0x80000004) 
              , (0x80000004, 0x80000008, 0x80020004) 
              , (0xFFFFFFF0, 0xFFFFFFF4, 0xFFFFFFF4) 
              , (0xFFFFFFF4, 0xFFFFFFF8, 0xFFFFFFF4) 
              , (0xFFFFFFF8, 0xFFFFFFFC, 0xFFFFFFF4) 
              , (0xFFFFFFFC, 0x80000000, 0xFFFFFFF4) 
              , (0x80000000, 0x80000004, 0xFFFFFFF4) 
              , (0x7FFFFFFC, 0x00000000, 0x7FFE0000) 
              , (0x07654320, 0x07654324, 0x07654300) 
              , (0x00000004, 0x00000008, 0x00000008) 
              , (0x00000008, 0x0000000C, 0x0000000C) 
              , (0x0000000C, 0x00000010, 0x00000010) 
              , (0x00000010, 0x00000014, 0x00000014) 
              , (0x0000001C, 0x00000020, 0x00000028) 
              , (0x00000020, 0x00000024, 0x00000024)
              , (0x0000003C, 0x00000040, 0x00000040) 
              , (0x00000040, 0x00000044, 0x00000044) 
              , (0x0000007C, 0x00000080, 0x00000080) 
              , (0x00000080, 0x00000084, 0x00000084) 
              , (0x0000FFFC, 0x00010000, 0x00010000) 
              , (0x00010000, 0x00010004, 0x00010004) 
              , (0x00FFFFFC, 0x01000000, 0x01000000) 
              , (0x01000000, 0x01000004, 0x01000004) 
              , (0x7FFFFFFC, 0x00000000, 0x00000000) 
              , (0x00000000, 0x00000004, 0x7FFFFFFC) 
              ]


-- testOutputH = [ (0x80000000, 0x80000004, 0x80000000) 
--               , (0x80000000, 0x80000004, 0x80000000) 
--               , (0x80000000, 0x80000004, 0x80000004) 
--               , (0x80000008, 0x8000000C, 0x80000004) 
--               , (0x80000004, 0x80000008, 0x80020004) 
--               , (0xFFFFFFF0, 0xFFFFFFF4, 0xFFFFFFF4) 
--               , (0xFFFFFFF4, 0xFFFFFFF8, 0xFFFFFFF4) 
--               , (0xFFFFFFF8, 0xFFFFFFFC, 0xFFFFFFF4) 
--               , (0xFFFFFFFC, 0x80000000, 0xFFFFFFF4) 
--               , (0x80000000, 0x80000004, 0xFFFFFFF4) 
--               , (0x7FFFFFFC, 0x00000000, 0x7FFE0000) 
--               , (0x07654320, 0x07654324, 0x07654300) 
--               , (0x00000004, 0x00000008, 0x00000008) 
--               , (0x00000008, 0x0000000C, 0x0000000C) 
--               , (0x0000000C, 0x00000010, 0x00000010) 
--               , (0x00000010, 0x00000014, 0x00000014) 
--               , (0x0000001C, 0x00000020, 0x00000028) 
--               , (0x00000020, 0x00000024, 0x00000024)
--               , (0x0000003C, 0x00000040, 0x00000040) 
--               , (0x00000040, 0x00000044, 0x00000044) 
--               , (0x0000007C, 0x00000080, 0x00000080) 
--               , (0x00000080, 0x00000084, 0x00000084) 
--               , (0x0000FFFC, 0x00010000, 0x00010000) 
--               , (0x00010000, 0x00010004, 0x00010004) 
--               , (0x00FFFFFC, 0x01000000, 0x01000000) 
--               , (0x01000000, 0x01000004, 0x01000004) 
--               , (0x7FFFFFFC, 0x00000000, 0x00000000) 
--               , (0x00000000, 0x00000004, 0x7FFFFFFC) 
--               ]


delay2 :: DSignal n Int -> DSignal (n + 2) Int
delay2 = delayI

results = DL.take (DL.length testInputH) (simulate programCounterS testInputH)

testOne testNum (reset, pcsel, idata, jt) actual@(pcA, pcIncA, pcOffsetA)
  expect@(pcE, pcIncE, pcOffsetE) = do
  
  when (or [pcA /= pcE, pcIncA /= pcIncE, pcOffsetA /= pcOffsetE]) $
    do print "-------------------------------------------------------"
       putStrLn $ "Test Number: " DL.++ (show testNum)
       putStrLn $ "         NB: " DL.++ (comments DL.!! testNum)
       putStrLn $ "      reset: " DL.++ show reset
       putStrLn $ "      pcsel: " DL.++ show pcsel
       putStrLn $ "      idata: " DL.++ show idata
       putStrLn $ "         jt: " DL.++ show jt
       putStrLn ""
  
  let yap name expected got = do
        putStrLn $ DL.concat [ "Expected ", name, " = "
                             , show expected , "\nGot:"
                             , "                "
                             , show got, "\n                    "
                             , [if x==y then ' ' else '^' | (x, y) <- DL.zip (show expected) (show got)]
                             ]
  when (pcA /= pcE) $
    yap "      pc" pcE pcA    
  when (pcIncA /= pcIncE) $
    yap "   pcInc" pcIncE pcIncA
  when (pcOffsetA /= pcOffsetE) $
    yap "pcOffset" pcOffsetE pcOffsetA
    
  if (or [pcA /= pcE, pcIncA /= pcIncE, pcOffsetA /= pcOffsetE])
    then return True -- did find error
    else return False


     
testAll bailAfterFail = do
  let xs = DL.zip4 [1..] testInputH results testOutputH
  forM_ xs (\(n, x, y, z) -> do failed <- testOne n x y z
                                if failed && bailAfterFail
                                  then fail "failed"
                                  else return ())
    
nice4 (w, x,y,z) = (fromIntegral w, fromIntegral x, fromIntegral y, fromIntegral z)
nice3 (x,y,z) = (fromIntegral x, fromIntegral y, fromIntegral z)

    
manualInspect = DL.zip4 [1..] x y z
  where x = DL.map nice4 testInputH
        y = DL.map nice3 results
        z = DL.map nice3 testOutputH  

comments = [ "this is a null comment, tests start at 1 not 0, and this is at 0 :)"
           , "reset, PC==0x80000000"
           , "reset, PC==0x80000000"
           , "reset, PC==0x80000000"
           , "xadr, PC==0x80000008, offset=-2"
           , "illop, PC==0x80000004, offset=0x7fff"
           , "jmp, pc==0XFFFFFFF0"
           , "inc, pc==0xFFFFFFF4, offset=-1"
           , "inc, pc==0xFFFFFFF8, offset=-1"
           , "inc, pc==0xFFFFFFFC, offset=-1"
           , "inc, pc==0x80000000, offset=-1"
           , "jmp to user mode, PC==0x7FFFFFFC, offset=0x8000"
           , "jmp to super mode?, PC==0x07654320,e offset=-9"
           , "jmp, PC==0x0"
           , "inc"
           , "inc"
           , "inc"
           , "br, offset=3, PC==0x1C"
           , "inc"
           , "jmp, PC==0x3C"
           , "inc"
           , "jmp, PC==0x7C"
           , "inc"
           , "jmp, PC==0xFFFC"
           , "inc"
           , "jmp, PC==0xFFFFFC"
           , "inc"
           , "jmp, PC==0x7FFFFFFC"
           , "inc"
           ]



-----------------------------------------------------------------------------
-- Verilog Testing

topEntity = programCounterS


testInput :: Signal (BitVector 1, BitVector 3, BitVector 16, BitVector 32)
testInput = stimuliGenerator
  $(v [ (1, 0x00000003, 0x0000FFFF, 0x00000000) :: (Bit, BitVector 3, BitVector 16, Word32)
      , (1, 0x00000003, 0x0000FFFF, 0x00000000)
      , (1, 0x00000003, 0x0000FFFF, 0x00000000)
      , (1, 0x00000004, 0x00000000, 0x00000000)
      , (0, 0x00000004, 0x0000FFFE, 0x00000000)
      , (0, 0x00000003, 0x00007FFF, 0x00000000)
      , (0, 0x00000002, 0x00000000, 0xFFFFFFF0)
      , (0, 0x00000000, 0x0000FFFF, 0x00000000)
      , (0, 0x00000000, 0x0000FFFE, 0x00000000)
      , (0, 0x00000000, 0x0000FFFD, 0x00000000)
      , (0, 0x00000000, 0x0000FFFC, 0x00000000)
      , (0, 0x00000002, 0x00008000, 0x7FFFFFFF)
      , (0, 0x00000002, 0x0000FFF7, 0x87654321)
      , (0, 0x00000002, 0x00000000, 0x00000004)
      , (0, 0x00000000, 0x00000000, 0x00000000)
      , (0, 0x00000000, 0x00000000, 0x00000000)
      , (0, 0x00000000, 0x00000000, 0x00000000)
      , (0, 0x00000001, 0x00000002, 0x000000F0)
      , (0, 0x00000000, 0x00000000, 0x00000000)
      , (0, 0x00000002, 0x00000000, 0x0000003C)
      , (0, 0x00000000, 0x00000000, 0x00000000)
      , (0, 0x00000002, 0x00000000, 0x0000007C)
      , (0, 0x00000000, 0x00000000, 0x00000000)
      , (0, 0x00000002, 0x00000000, 0x0000FFFC)
      , (0, 0x00000000, 0x00000000, 0x00000000)
      , (0, 0x00000002, 0x00000000, 0x00FFFFFC)
      , (0, 0x00000000, 0x00000000, 0x00000000)
      , (0, 0x00000002, 0x00000000, 0x7FFFFFFC)
      , (0, 0x00000000, 0x0000FFFE, 0x00000000)
      ])

expectedOutput :: Signal (Word32, Word32, Word32) -> Signal Bool
expectedOutput = outputVerifier
  $(v [ (0x00000000, 0x00000004, 0x00000000) :: (Word32, Word32, Word32)
      , (0x80000000, 0x80000004, 0x80000000)
      , (0x80000000, 0x80000004, 0x80000000)
      , (0x80000000, 0x80000004, 0x80000004)
      , (0x80000008, 0x8000000C, 0x80000004)
      , (0x80000004, 0x80000008, 0x80020004)
      , (0xFFFFFFF0, 0xFFFFFFF4, 0xFFFFFFF4)
      , (0xFFFFFFF4, 0xFFFFFFF8, 0xFFFFFFF4)
      , (0xFFFFFFF8, 0xFFFFFFFC, 0xFFFFFFF4)
      , (0xFFFFFFFC, 0x80000000, 0xFFFFFFF4)
      , (0x80000000, 0x80000004, 0xFFFFFFF4)
      , (0x7FFFFFFC, 0x00000000, 0x7FFE0000)
      , (0x07654320, 0x07654324, 0x07654300)
      , (0x00000004, 0x00000008, 0x00000008)
      , (0x00000008, 0x0000000C, 0x0000000C)
      , (0x0000000C, 0x00000010, 0x00000010)
      , (0x00000010, 0x00000014, 0x00000014)
      , (0x0000001C, 0x00000020, 0x00000028)
      , (0x00000020, 0x00000024, 0x00000024)
      , (0x0000003C, 0x00000040, 0x00000040)
      , (0x00000040, 0x00000044, 0x00000044)
      , (0x0000007C, 0x00000080, 0x00000080)
      , (0x00000080, 0x00000084, 0x00000084)
      , (0x0000FFFC, 0x00010000, 0x00010000)
      , (0x00010000, 0x00010004, 0x00010004)
      , (0x00FFFFFC, 0x01000000, 0x01000000)
      , (0x01000000, 0x01000004, 0x01000004)
      , (0x7FFFFFFC, 0x00000000, 0x00000000)
      , (0x00000000, 0x00000004, 0x7FFFFFFC)
      ])





