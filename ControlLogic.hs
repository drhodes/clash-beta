{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE BinaryLiterals #-}

module ControlLogic where

import CLaSH.Prelude
import CLaSH.Sized.Vector
import Data.Bits
import Types
import qualified Data.List as DL

ctl :: (BitVector 6, Bit, Bit, Bit) -> ControlOut
ctl (op, reset, irq, z) =
  ControlOut alufn asel bsel moe mwr pcsel ra2sel wasel wdsel werf
  
  where
    RomOut   alufn asel bsel moe mwr' pcsel' ra2sel wasel' wdsel' werf' = ctlRom op

    pcsel = modPcSel op z irq pcsel'
    wasel = if irq == 1 then 1 else wasel'
    wdsel = if irq == 1 then 0 else wdsel'
    werf = if irq == 1 then 1 else werf'
    mwr = if reset == 1
          then 0
          else if irq == 1
               then 0
               else mwr'

modPcSel :: BitVector 6 -> Bit -> Bit -> BitVector 3 -> BitVector 3
modPcSel op z irq fromCtlRom =
  if irq == 1
  then 4
  else if muxB == 1
       then if muxA == 1
            then 0b001 :: BitVector 3
            else 0b000 :: BitVector 3
       else fromCtlRom
  where (nop5, nop4, nop3, nop2, nop1, nop0) = ( complement $ op!5
                                               , complement $ op!4
                                               , complement $ op!3
                                               , complement $ op!2
                                               , complement $ op!1
                                               , complement $ op!0 )
        isBEQ = nop5 .&. op!4 .&. op!3 .&. op!2 .&. nop1 .&. nop0
        isBNE = nop5 .&. op!4 .&. op!3 .&. op!2 .&. nop1 .&. op!0
        muxA = (z .&. isBEQ) .|. ((complement z) .&. isBNE)
        muxB = isBEQ .|. isBNE

ctlRom op  = case op of
  0b011000 -> RomOut 0b010000 0 1 1 0 0b000 0 0 0b10 1  -- LD *
  0b011001 -> RomOut 0b010000 0 1 0 1 0b000 1 0 0b00 0  -- ST *
  0b011011 -> RomOut 0b000000 0 0 0 0 0b010 0 0 0b00 1  -- JMP *
  0b011100 -> RomOut 0b000000 0 0 0 0 0b000 0 0 0b00 1  -- BEQ, Z01:0, submod handles pcsel *
  0b011101 -> RomOut 0b000000 0 0 0 0 0b000 0 0 0b00 1  -- BNE, Z00:1, submod handles pcsel *
  0b011111 -> RomOut 0b101010 1 0 1 0 0b000 0 0 0b10 1  -- LDR *
  0b100000 -> RomOut 0b010000 0 0 0 0 0b000 0 0 0b01 1  -- ADD
  0b100001 -> RomOut 0b010001 0 0 0 0 0b000 0 0 0b01 1  -- SUB
  0b100010 -> illop                                     -- [normally MUL, but ILLOP for our ALU]
  0b100011 -> illop                                     -- [normally DIV, but ILOOP for our ALU]
  0b100100 -> RomOut 0b000011 0 0 0 0 0b000 0 0 0b01 1  -- CMPEQ
  0b100101 -> RomOut 0b000101 0 0 0 0 0b000 0 0 0b01 1  -- CMPLT
  0b100110 -> RomOut 0b000111 0 0 0 0 0b000 0 0 0b01 1  -- CMPLE
  0b101000 -> RomOut 0b101000 0 0 0 0 0b000 0 0 0b01 1  -- AND
  0b101001 -> RomOut 0b101110 0 0 0 0 0b000 0 0 0b01 1  -- OR
  0b101010 -> RomOut 0b100110 0 0 0 0 0b000 0 0 0b01 1  -- XOR
  0b101011 -> RomOut 0b101001 0 0 0 0 0b000 0 0 0b01 1  -- XNOR
  0b101100 -> RomOut 0b110000 0 0 0 0 0b000 0 0 0b01 1  -- SHL
  0b101101 -> RomOut 0b110001 0 0 0 0 0b000 0 0 0b01 1  -- SHR
  0b101110 -> RomOut 0b110011 0 0 0 0 0b000 0 0 0b01 1  -- SRA
  0b110000 -> RomOut 0b010000 0 1 0 0 0b000 0 0 0b01 1  -- ADDC
  0b110001 -> RomOut 0b010001 0 1 0 0 0b000 0 0 0b01 1  -- SUBC
  0b110010 -> illop                                     -- [normally MULC, but ILLOP for our ALU]
  0b110011 -> illop                                     -- [normally DIVC, but ILLOP for our ALU]
  0b110100 -> RomOut 0b000011 0 1 0 0 0b000 0 0 0b01 1  -- CMPEQC
  0b110101 -> RomOut 0b000101 0 1 0 0 0b000 0 0 0b01 1  -- CMPLTC
  0b110110 -> RomOut 0b000111 0 1 0 0 0b000 0 0 0b01 1  -- CMPLEC
  0b111000 -> RomOut 0b101000 0 1 0 0 0b000 0 0 0b01 1  -- ANDC
  0b111001 -> RomOut 0b101110 0 1 0 0 0b000 0 0 0b01 1  -- ORC
  0b111010 -> RomOut 0b100110 0 1 0 0 0b000 0 0 0b01 1  -- XORC
  0b111011 -> RomOut 0b101001 0 1 0 0 0b000 0 0 0b01 1  -- XNORC
  0b111100 -> RomOut 0b110000 0 1 0 0 0b000 0 0 0b01 1  -- SHLC
  0b111101 -> RomOut 0b110001 0 1 0 0 0b000 0 0 0b01 1  -- SHRC
  0b111110 -> RomOut 0b110011 0 1 0 0 0b000 0 0 0b01 1  -- SRAC
  _ -> illop
  where
    illop = RomOut 0b000000 0 0 0 0 0b011 0 1 0b00 1 

topEntity = ctl

-----------------------------------------------------------------------
-- testing

verify testNum name x y =
  if fromIntegral x == fromIntegral y
  then return ()
  else do putStrLn "-------------------------------------------------------"
          print ("fail", testNum, name, x, y)
          
ver testNum f' f name = case f' of
  (Just r) -> verify testNum name r f
  Nothing -> return () --print ("hi", name, testNum)



testCtlOne testNum args@(op, reset, irq, z)
  expected@[alufn', asel', bsel', moe', mwr', pcsel', ra2sel', wasel', wdsel', werf'] =
  
  do let ControlOut alufn asel bsel moe mwr pcsel ra2sel wasel wdsel werf = ctl args
         yap s x = putStrLn $ DL.concat [s, show x]

     ver testNum alufn' alufn "alufn"
     ver testNum asel' asel "asel"
     ver testNum bsel' bsel "bsel"
     ver testNum moe' moe "moe"
     ver testNum mwr' mwr "mwr"
     ver testNum pcsel' pcsel "pcsel"
     ver testNum ra2sel' ra2sel "ra2sel"
     ver testNum wasel' wasel "wasel"
     ver testNum wdsel' wdsel "wdsel"
     ver testNum werf' werf "werf"
  

testCtlAll = do
  let x = 0xdeadbeef
      f y = if y == x then Nothing else Just y
      m xs = DL.map f xs
  
  testCtlOne 1 (0b000000, 0, 0, 0) $ m [x, x, x, x, 0b0, 0b011, x, 0b1, 0b00, 0b1] --   1: op=0b000000 ???
  testCtlOne 2 (0b000000, 0, 0, 1) $ m [x, x, x, x, 0, 0b011, x, 1, 0b00, 1] --   : op=0b000000 ???
  testCtlOne 3 (0b000000, 0, 1, 0) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] --   : op=0b000000 ???
  testCtlOne 4 (0b000000, 0, 1, 1) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] --   : op=0b000000 ???
  testCtlOne 5 (0b000000, 1, 0, 0) $ m [x, x, x, x, 0, x, x, x, x, x] --   : op=0b000000 ???
  testCtlOne 6 (0b000000, 1, 0, 1) $ m [x, x, x, x, 0, x, x, x, x, x] --   : op=0b000000 ???
  testCtlOne 7 (0b000000, 1, 1, 0) $ m [x, x, x, x, 0, x, x, x, x, x] --   : op=0b000000 ???
  testCtlOne 8 (0b000000, 1, 1, 1) $ m [x, x, x, x, 0, x, x, x, x, x] --   : op=0b000000 ???
  testCtlOne 9 (0b000001, 0, 0, 0) $ m [x, x, x, x, 0, 0b011, x, 1, 0b00, 1] --   : op=0b000001 ???
  testCtlOne 10 (0b000001, 0, 0, 1) $ m [x, x, x, x, 0, 0b011, x, 1, 0b00, 1] --  : op=0b000001 ???
  testCtlOne 11 (0b000001, 0, 1, 0) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] --  : op=0b000001 ???
  testCtlOne 12 (0b000001, 0, 1, 1) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] --  : op=0b000001 ???
  testCtlOne 13 (0b000001, 1, 0, 0) $ m [x, x, x, x, 0, x, x, x, x, x] --  : op=0b000001 ???
  testCtlOne 14 (0b000001, 1, 0, 1) $ m [x, x, x, x, 0, x, x, x, x, x] --  : op=0b000001 ???
  testCtlOne 15 (0b000001, 1, 1, 0) $ m [x, x, x, x, 0, x, x, x, x, x] --  : op=0b000001 ???
  testCtlOne 16 (0b000001, 1, 1, 1) $ m [x, x, x, x, 0, x, x, x, x, x] --  : op=0b000001 ???
  testCtlOne 17 (0b000010, 0, 0, 0) $ m [x, x, x, x, 0, 0b011, x, 1, 0b00, 1] --  : op=0b000010 ???
  testCtlOne 18 (0b000010, 0, 0, 1) $ m [x, x, x, x, 0, 0b011, x, 1, 0b00, 1] --  : op=0b000010 ???
  testCtlOne 19 (0b000010, 0, 1, 0) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] --  : op=0b000010 ???
  testCtlOne 20 (0b000010, 0, 1, 1) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] --  : op=0b000010 ???
  testCtlOne 21 (0b000010, 1, 0, 0) $ m [x, x, x, x, 0, x, x, x, x, x] --  : op=0b000010 ???
  testCtlOne 22 (0b000010, 1, 0, 1) $ m [x, x, x, x, 0, x, x, x, x, x] --  : op=0b000010 ???
  testCtlOne 23 (0b000010, 1, 1, 0) $ m [x, x, x, x, 0, x, x, x, x, x] --  : op=0b000010 ???
  testCtlOne 24 (0b000010, 1, 1, 1) $ m [x, x, x, x, 0, x, x, x, x, x] --  : op=0b000010 ???
  testCtlOne 25 (0b000011, 0, 0, 0) $ m [x, x, x, x, 0, 0b011, x, 1, 0b00, 1] --  : op=0b000011 ???
  testCtlOne 26 (0b000011, 0, 0, 1) $ m [x, x, x, x, 0, 0b011, x, 1, 0b00, 1] --  : op=0b000011 ???
  testCtlOne 27 (0b000011, 0, 1, 0) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] --  : op=0b000011 ???
  testCtlOne 28 (0b000011, 0, 1, 1) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] --  : op=0b000011 ???
  testCtlOne 29 (0b000011, 1, 0, 0) $ m [x, x, x, x, 0, x, x, x, x, x] --  : op=0b000011 ???
  testCtlOne 30 (0b000011, 1, 0, 1) $ m [x, x, x, x, 0, x, x, x, x, x] --  : op=0b000011 ???
  testCtlOne 31 (0b000011, 1, 1, 0) $ m [x, x, x, x, 0, x, x, x, x, x] --  : op=0b000011 ???
  testCtlOne 32 (0b000011, 1, 1, 1) $ m [x, x, x, x, 0, x, x, x, x, x] --  : op=0b000011 ???
  testCtlOne 33 (0b000100, 0, 0, 0) $ m [x, x, x, x, 0, 0b011, x, 1, 0b00, 1] --  : op=0b000100 ???
  testCtlOne 34 (0b000100, 0, 0, 1) $ m [x, x, x, x, 0, 0b011, x, 1, 0b00, 1] --  : op=0b000100 ???
  testCtlOne 35 (0b000100, 0, 1, 0) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] --  : op=0b000100 ???
  testCtlOne 36 (0b000100, 0, 1, 1) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] --  : op=0b000100 ???
  testCtlOne 37 (0b000100, 1, 0, 0) $ m [x, x, x, x, 0, x, x, x, x, x] --  : op=0b000100 ???
  testCtlOne 38 (0b000100, 1, 0, 1) $ m [x, x, x, x, 0, x, x, x, x, x] --  : op=0b000100 ???
  testCtlOne 39 (0b000100, 1, 1, 0) $ m [x, x, x, x, 0, x, x, x, x, x] --  : op=0b000100 ???
  testCtlOne 40 (0b000100, 1, 1, 1) $ m [x, x, x, x, 0, x, x, x, x, x] --  : op=0b000100 ???
  testCtlOne 41 (0b000101, 0, 0, 0) $ m [x, x, x, x, 0, 0b011, x, 1, 0b00, 1] --  : op=0b000101 ???
  testCtlOne 42 (0b000101, 0, 0, 1) $ m [x, x, x, x, 0, 0b011, x, 1, 0b00, 1] --  : op=0b000101 ???
  testCtlOne 43 (0b000101, 0, 1, 0) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] --  : op=0b000101 ???
  testCtlOne 44 (0b000101, 0, 1, 1) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] --  : op=0b000101 ???
  testCtlOne 45 (0b000101, 1, 0, 0) $ m [x, x, x, x, 0, x, x, x, x, x] --  : op=0b000101 ???
  testCtlOne 46 (0b000101, 1, 0, 1) $ m [x, x, x, x, 0, x, x, x, x, x] --  : op=0b000101 ???
  testCtlOne 47 (0b000101, 1, 1, 0) $ m [x, x, x, x, 0, x, x, x, x, x] --  : op=0b000101 ???
  testCtlOne 48 (0b000101, 1, 1, 1) $ m [x, x, x, x, 0, x, x, x, x, x] --  : op=0b000101 ???
  testCtlOne 49 (0b000110, 0, 0, 0) $ m [x, x, x, x, 0, 0b011, x, 1, 0b00, 1] --  : op=0b000110 ???
  testCtlOne 50 (0b000110, 0, 0, 1) $ m [x, x, x, x, 0, 0b011, x, 1, 0b00, 1] --  : op=0b000110 ???
  testCtlOne 51 (0b000110, 0, 1, 0) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] --  : op=0b000110 ???
  testCtlOne 52 (0b000110, 0, 1, 1) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] --  : op=0b000110 ???
  testCtlOne 53 (0b000110, 1, 0, 0) $ m [x, x, x, x, 0, x, x, x, x, x] --  : op=0b000110 ???
  testCtlOne 54 (0b000110, 1, 0, 1) $ m [x, x, x, x, 0, x, x, x, x, x] --  : op=0b000110 ???
  testCtlOne 55 (0b000110, 1, 1, 0) $ m [x, x, x, x, 0, x, x, x, x, x] --  : op=0b000110 ???
  testCtlOne 56 (0b000110, 1, 1, 1) $ m [x, x, x, x, 0, x, x, x, x, x] --  : op=0b000110 ???
  testCtlOne 57 (0b000111, 0, 0, 0) $ m [x, x, x, x, 0, 0b011, x, 1, 0b00, 1] --  : op=0b000111 ???
  testCtlOne 58 (0b000111, 0, 0, 1) $ m [x, x, x, x, 0, 0b011, x, 1, 0b00, 1] --  : op=0b000111 ???
  testCtlOne 59 (0b000111, 0, 1, 0) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] --  : op=0b000111 ???
  testCtlOne 60 (0b000111, 0, 1, 1) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] --  : op=0b000111 ???
  testCtlOne 61 (0b000111, 1, 0, 0) $ m [x, x, x, x, 0, x, x, x, x, x] --  : op=0b000111 ???
  testCtlOne 62 (0b000111, 1, 0, 1) $ m [x, x, x, x, 0, x, x, x, x, x] --  : op=0b000111 ???
  testCtlOne 63 (0b000111, 1, 1, 0) $ m [x, x, x, x, 0, x, x, x, x, x] --  : op=0b000111 ???
  testCtlOne 64 (0b000111, 1, 1, 1) $ m [x, x, x, x, 0, x, x, x, x, x] --  : op=0b000111 ???
  testCtlOne 65 (0b001000, 0, 0, 0) $ m [x, x, x, x, 0, 0b011, x, 1, 0b00, 1] --  : op=0b001000 ???
  testCtlOne 66 (0b001000, 0, 0, 1) $ m [x, x, x, x, 0, 0b011, x, 1, 0b00, 1] --  : op=0b001000 ???
  testCtlOne 67 (0b001000, 0, 1, 0) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] --  : op=0b001000 ???
  testCtlOne 68 (0b001000, 0, 1, 1) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] --  : op=0b001000 ???
  testCtlOne 69 (0b001000, 1, 0, 0) $ m [x, x, x, x, 0, x, x, x, x, x] --  : op=0b001000 ???
  testCtlOne 70 (0b001000, 1, 0, 1) $ m [x, x, x, x, 0, x, x, x, x, x] --  : op=0b001000 ???
  testCtlOne 71 (0b001000, 1, 1, 0) $ m [x, x, x, x, 0, x, x, x, x, x] --  : op=0b001000 ???
  testCtlOne 72 (0b001000, 1, 1, 1) $ m [x, x, x, x, 0, x, x, x, x, x] --  : op=0b001000 ???
  testCtlOne 73 (0b001001, 0, 0, 0) $ m [x, x, x, x, 0, 0b011, x, 1, 0b00, 1] --  : op=0b001001 ???
  testCtlOne 74 (0b001001, 0, 0, 1) $ m [x, x, x, x, 0, 0b011, x, 1, 0b00, 1] --  : op=0b001001 ???
  testCtlOne 75 (0b001001, 0, 1, 0) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] --  : op=0b001001 ???
  testCtlOne 76 (0b001001, 0, 1, 1) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] --  : op=0b001001 ???
  testCtlOne 77 (0b001001, 1, 0, 0) $ m [x, x, x, x, 0, x, x, x, x, x] --  : op=0b001001 ???
  testCtlOne 78 (0b001001, 1, 0, 1) $ m [x, x, x, x, 0, x, x, x, x, x] --  : op=0b001001 ???
  testCtlOne 79 (0b001001, 1, 1, 0) $ m [x, x, x, x, 0, x, x, x, x, x] --  : op=0b001001 ???
  testCtlOne 80 (0b001001, 1, 1, 1) $ m [x, x, x, x, 0, x, x, x, x, x] --  : op=0b001001 ???
  testCtlOne 81 (0b001010, 0, 0, 0) $ m [x, x, x, x, 0, 0b011, x, 1, 0b00, 1] --  : op=0b001010 ???
  testCtlOne 82 (0b001010, 0, 0, 1) $ m [x, x, x, x, 0, 0b011, x, 1, 0b00, 1] --  : op=0b001010 ???
  testCtlOne 83 (0b001010, 0, 1, 0) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] --  : op=0b001010 ???
  testCtlOne 84 (0b001010, 0, 1, 1) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] --  : op=0b001010 ???
  testCtlOne 85 (0b001010, 1, 0, 0) $ m [x, x, x, x, 0, x, x, x, x, x] --  : op=0b001010 ???
  testCtlOne 86 (0b001010, 1, 0, 1) $ m [x, x, x, x, 0, x, x, x, x, x] --  : op=0b001010 ???
  testCtlOne 87 (0b001010, 1, 1, 0) $ m [x, x, x, x, 0, x, x, x, x, x] --  : op=0b001010 ???
  testCtlOne 88 (0b001010, 1, 1, 1) $ m [x, x, x, x, 0, x, x, x, x, x] --  : op=0b001010 ???
  testCtlOne 89 (0b001011, 0, 0, 0) $ m [x, x, x, x, 0, 0b011, x, 1, 0b00, 1] --  : op=0b001011 ???
  testCtlOne 90 (0b001011, 0, 0, 1) $ m [x, x, x, x, 0, 0b011, x, 1, 0b00, 1] --  : op=0b001011 ???
  testCtlOne 91 (0b001011, 0, 1, 0) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] --  : op=0b001011 ???
  testCtlOne 92 (0b001011, 0, 1, 1) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] --  : op=0b001011 ???
  testCtlOne 93 (0b001011, 1, 0, 0) $ m [x, x, x, x, 0, x, x, x, x, x] --  : op=0b001011 ???
  testCtlOne 94 (0b001011, 1, 0, 1) $ m [x, x, x, x, 0, x, x, x, x, x] --  : op=0b001011 ???
  testCtlOne 95 (0b001011, 1, 1, 0) $ m [x, x, x, x, 0, x, x, x, x, x] --  : op=0b001011 ???
  testCtlOne 96 (0b001011, 1, 1, 1) $ m [x, x, x, x, 0, x, x, x, x, x] --  : op=0b001011 ???
  testCtlOne 97 (0b001100, 0, 0, 0) $ m [x, x, x, x, 0, 0b011, x, 1, 0b00, 1] --  : op=0b001100 ???
  testCtlOne 98 (0b001100, 0, 0, 1) $ m [x, x, x, x, 0, 0b011, x, 1, 0b00, 1] --  : op=0b001100 ???
  testCtlOne 99 (0b001100, 0, 1, 0) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] --  : op=0b001100 ???
  testCtlOne 100 (0b001100, 0, 1, 1) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b001100 ???
  testCtlOne 101 (0b001100, 1, 0, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b001100 ???
  testCtlOne 102 (0b001100, 1, 0, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b001100 ???
  testCtlOne 103 (0b001100, 1, 1, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b001100 ???
  testCtlOne 104 (0b001100, 1, 1, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b001100 ???
  testCtlOne 105 (0b001101, 0, 0, 0) $ m [x, x, x, x, 0, 0b011, x, 1, 0b00, 1] -- : op=0b001101 ???
  testCtlOne 106 (0b001101, 0, 0, 1) $ m [x, x, x, x, 0, 0b011, x, 1, 0b00, 1] -- : op=0b001101 ???
  testCtlOne 107 (0b001101, 0, 1, 0) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b001101 ???
  testCtlOne 108 (0b001101, 0, 1, 1) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b001101 ???
  testCtlOne 109 (0b001101, 1, 0, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b001101 ???
  testCtlOne 110 (0b001101, 1, 0, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b001101 ???
  testCtlOne 111 (0b001101, 1, 1, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b001101 ???
  testCtlOne 112 (0b001101, 1, 1, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b001101 ???
  testCtlOne 113 (0b001110, 0, 0, 0) $ m [x, x, x, x, 0, 0b011, x, 1, 0b00, 1] -- : op=0b001110 ???
  testCtlOne 114 (0b001110, 0, 0, 1) $ m [x, x, x, x, 0, 0b011, x, 1, 0b00, 1] -- : op=0b001110 ???
  testCtlOne 115 (0b001110, 0, 1, 0) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b001110 ???
  testCtlOne 116 (0b001110, 0, 1, 1) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b001110 ???
  testCtlOne 117 (0b001110, 1, 0, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b001110 ???
  testCtlOne 118 (0b001110, 1, 0, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b001110 ???
  testCtlOne 119 (0b001110, 1, 1, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b001110 ???
  testCtlOne 120 (0b001110, 1, 1, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b001110 ???
  testCtlOne 121 (0b001111, 0, 0, 0) $ m [x, x, x, x, 0, 0b011, x, 1, 0b00, 1] -- : op=0b001111 ???
  testCtlOne 122 (0b001111, 0, 0, 1) $ m [x, x, x, x, 0, 0b011, x, 1, 0b00, 1] -- : op=0b001111 ???
  testCtlOne 123 (0b001111, 0, 1, 0) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b001111 ???
  testCtlOne 124 (0b001111, 0, 1, 1) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b001111 ???
  testCtlOne 125 (0b001111, 1, 0, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b001111 ???
  testCtlOne 126 (0b001111, 1, 0, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b001111 ???
  testCtlOne 127 (0b001111, 1, 1, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b001111 ???
  testCtlOne 128 (0b001111, 1, 1, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b001111 ???
  testCtlOne 129 (0b010000, 0, 0, 0) $ m [x, x, x, x, 0, 0b011, x, 1, 0b00, 1] -- : op=0b010000 ???
  testCtlOne 130 (0b010000, 0, 0, 1) $ m [x, x, x, x, 0, 0b011, x, 1, 0b00, 1] -- : op=0b010000 ???
  testCtlOne 131 (0b010000, 0, 1, 0) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b010000 ???
  testCtlOne 132 (0b010000, 0, 1, 1) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b010000 ???
  testCtlOne 133 (0b010000, 1, 0, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b010000 ???
  testCtlOne 134 (0b010000, 1, 0, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b010000 ???
  testCtlOne 135 (0b010000, 1, 1, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b010000 ???
  testCtlOne 136 (0b010000, 1, 1, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b010000 ???
  testCtlOne 137 (0b010001, 0, 0, 0) $ m [x, x, x, x, 0, 0b011, x, 1, 0b00, 1] -- : op=0b010001 ???
  testCtlOne 138 (0b010001, 0, 0, 1) $ m [x, x, x, x, 0, 0b011, x, 1, 0b00, 1] -- : op=0b010001 ???
  testCtlOne 139 (0b010001, 0, 1, 0) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b010001 ???
  testCtlOne 140 (0b010001, 0, 1, 1) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b010001 ???
  testCtlOne 141 (0b010001, 1, 0, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b010001 ???
  testCtlOne 142 (0b010001, 1, 0, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b010001 ???
  testCtlOne 143 (0b010001, 1, 1, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b010001 ???
  testCtlOne 144 (0b010001, 1, 1, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b010001 ???
  testCtlOne 145 (0b010010, 0, 0, 0) $ m [x, x, x, x, 0, 0b011, x, 1, 0b00, 1] -- : op=0b010010 ???
  testCtlOne 146 (0b010010, 0, 0, 1) $ m [x, x, x, x, 0, 0b011, x, 1, 0b00, 1] -- : op=0b010010 ???
  testCtlOne 147 (0b010010, 0, 1, 0) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b010010 ???
  testCtlOne 148 (0b010010, 0, 1, 1) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b010010 ???
  testCtlOne 149 (0b010010, 1, 0, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b010010 ???
  testCtlOne 150 (0b010010, 1, 0, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b010010 ???
  testCtlOne 151 (0b010010, 1, 1, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b010010 ???
  testCtlOne 152 (0b010010, 1, 1, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b010010 ???
  testCtlOne 153 (0b010011, 0, 0, 0) $ m [x, x, x, x, 0, 0b011, x, 1, 0b00, 1] -- : op=0b010011 ???
  testCtlOne 154 (0b010011, 0, 0, 1) $ m [x, x, x, x, 0, 0b011, x, 1, 0b00, 1] -- : op=0b010011 ???
  testCtlOne 155 (0b010011, 0, 1, 0) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b010011 ???
  testCtlOne 156 (0b010011, 0, 1, 1) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b010011 ???
  testCtlOne 157 (0b010011, 1, 0, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b010011 ???
  testCtlOne 158 (0b010011, 1, 0, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b010011 ???
  testCtlOne 159 (0b010011, 1, 1, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b010011 ???
  testCtlOne 160 (0b010011, 1, 1, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b010011 ???
  testCtlOne 161 (0b010100, 0, 0, 0) $ m [x, x, x, x, 0, 0b011, x, 1, 0b00, 1] -- : op=0b010100 ???
  testCtlOne 162 (0b010100, 0, 0, 1) $ m [x, x, x, x, 0, 0b011, x, 1, 0b00, 1] -- : op=0b010100 ???
  testCtlOne 163 (0b010100, 0, 1, 0) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b010100 ???
  testCtlOne 164 (0b010100, 0, 1, 1) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b010100 ???
  testCtlOne 165 (0b010100, 1, 0, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b010100 ???
  testCtlOne 166 (0b010100, 1, 0, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b010100 ???
  testCtlOne 167 (0b010100, 1, 1, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b010100 ???
  testCtlOne 168 (0b010100, 1, 1, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b010100 ???
  testCtlOne 169 (0b010101, 0, 0, 0) $ m [x, x, x, x, 0, 0b011, x, 1, 0b00, 1] -- : op=0b010101 ???
  testCtlOne 170 (0b010101, 0, 0, 1) $ m [x, x, x, x, 0, 0b011, x, 1, 0b00, 1] -- : op=0b010101 ???
  testCtlOne 171 (0b010101, 0, 1, 0) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b010101 ???
  testCtlOne 172 (0b010101, 0, 1, 1) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b010101 ???
  testCtlOne 173 (0b010101, 1, 0, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b010101 ???
  testCtlOne 174 (0b010101, 1, 0, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b010101 ???
  testCtlOne 175 (0b010101, 1, 1, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b010101 ???
  testCtlOne 176 (0b010101, 1, 1, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b010101 ???
  testCtlOne 177 (0b010110, 0, 0, 0) $ m [x, x, x, x, 0, 0b011, x, 1, 0b00, 1] -- : op=0b010110 ???
  testCtlOne 178 (0b010110, 0, 0, 1) $ m [x, x, x, x, 0, 0b011, x, 1, 0b00, 1] -- : op=0b010110 ???
  testCtlOne 179 (0b010110, 0, 1, 0) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b010110 ???
  testCtlOne 180 (0b010110, 0, 1, 1) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b010110 ???
  testCtlOne 181 (0b010110, 1, 0, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b010110 ???
  testCtlOne 182 (0b010110, 1, 0, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b010110 ???
  testCtlOne 183 (0b010110, 1, 1, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b010110 ???
  testCtlOne 184 (0b010110, 1, 1, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b010110 ???
  testCtlOne 185 (0b010111, 0, 0, 0) $ m [x, x, x, x, 0, 0b011, x, 1, 0b00, 1] -- : op=0b010111 ???
  testCtlOne 186 (0b010111, 0, 0, 1) $ m [x, x, x, x, 0, 0b011, x, 1, 0b00, 1] -- : op=0b010111 ???
  testCtlOne 187 (0b010111, 0, 1, 0) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b010111 ???
  testCtlOne 188 (0b010111, 0, 1, 1) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b010111 ???
  testCtlOne 189 (0b010111, 1, 0, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b010111 ???
  testCtlOne 190 (0b010111, 1, 0, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b010111 ???
  testCtlOne 191 (0b010111, 1, 1, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b010111 ???
  testCtlOne 192 (0b010111, 1, 1, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b010111 ???
  testCtlOne 193 (0b011000, 0, 0, 0) $ m [0b010000, 0, 1, 0b1, 0, 0b000, x, 0, 0b10, 1] -- : op=0b011000 0b0D
  testCtlOne 194 (0b011000, 0, 0, 1) $ m [0b010000, 0, 1, 0b1, 0, 0b000, x, 0, 0b10, 1] -- : op=0b011000 0b0D
  testCtlOne 195 (0b011000, 0, 1, 0) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b011000 0b0D
  testCtlOne 196 (0b011000, 0, 1, 1) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b011000 0b0D
  testCtlOne 197 (0b011000, 1, 0, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b011000 0b0D
  testCtlOne 198 (0b011000, 1, 0, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b011000 0b0D
  testCtlOne 199 (0b011000, 1, 1, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b011000 0b0D
  testCtlOne 200 (0b011000, 1, 1, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b011000 0b0D
  testCtlOne 201 (0b011001, 0, 0, 0) $ m [0b010000, 0, 1, 0, 1, 0b000, 1, x, x, 0] -- : op=0b011001 ST
  testCtlOne 202 (0b011001, 0, 0, 1) $ m [0b010000, 0, 1, 0, 1, 0b000, 1, x, x, 0] -- : op=0b011001 ST
  testCtlOne 203 (0b011001, 0, 1, 0) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b011001 ST
  testCtlOne 204 (0b011001, 0, 1, 1) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b011001 ST
  testCtlOne 205 (0b011001, 1, 0, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b011001 ST
  testCtlOne 206 (0b011001, 1, 0, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b011001 ST
  testCtlOne 207 (0b011001, 1, 1, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b011001 ST
  testCtlOne 208 (0b011001, 1, 1, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b011001 ST
  testCtlOne 209 (0b011010, 0, 0, 0) $ m [x, x, x, x, 0, 0b011, x, 1, 0b00, 1] -- : op=0b011010 ???
  testCtlOne 210 (0b011010, 0, 0, 1) $ m [x, x, x, x, 0, 0b011, x, 1, 0b00, 1] -- : op=0b011010 ???
  testCtlOne 211 (0b011010, 0, 1, 0) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b011010 ???
  testCtlOne 212 (0b011010, 0, 1, 1) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b011010 ???
  testCtlOne 213 (0b011010, 1, 0, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b011010 ???
  testCtlOne 214 (0b011010, 1, 0, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b011010 ???
  testCtlOne 215 (0b011010, 1, 1, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b011010 ???
  testCtlOne 216 (0b011010, 1, 1, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b011010 ???
  testCtlOne 217 (0b011011, 0, 0, 0) $ m [x, x, x, x, 0, 0b010, x, 0, 0b00, 1] -- : op=0b011011 JMP
  testCtlOne 218 (0b011011, 0, 0, 1) $ m [x, x, x, x, 0, 0b010, x, 0, 0b00, 1] -- : op=0b011011 JMP
  testCtlOne 219 (0b011011, 0, 1, 0) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b011011 JMP
  testCtlOne 220 (0b011011, 0, 1, 1) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b011011 JMP
  testCtlOne 221 (0b011011, 1, 0, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b011011 JMP
  testCtlOne 222 (0b011011, 1, 0, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b011011 JMP
  testCtlOne 223 (0b011011, 1, 1, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b011011 JMP
  testCtlOne 224 (0b011011, 1, 1, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b011011 JMP
  testCtlOne 225 (0b011100, 0, 0, 0) $ m [x, x, x, x, 0, 0b000, x, 0, 0b00, 1] -- : op=0b011100 BEQ
  testCtlOne 226 (0b011100, 0, 0, 1) $ m [x, x, x, x, 0, 0b001, x, 0, 0b00, 1] -- : op=0b011100 BEQ
  testCtlOne 227 (0b011100, 0, 1, 0) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b011100 BEQ
  testCtlOne 228 (0b011100, 0, 1, 1) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b011100 BEQ
  testCtlOne 229 (0b011100, 1, 0, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b011100 BEQ
  testCtlOne 230 (0b011100, 1, 0, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b011100 BEQ
  testCtlOne 231 (0b011100, 1, 1, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b011100 BEQ
  testCtlOne 232 (0b011100, 1, 1, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b011100 BEQ
  testCtlOne 233 (0b011101, 0, 0, 0) $ m [x, x, x, x, 0, 0b001, x, 0, 0b00, 1] -- : op=0b011101 BNE
  testCtlOne 234 (0b011101, 0, 0, 1) $ m [x, x, x, x, 0, 0b000, x, 0, 0b00, 1] -- : op=0b011101 BNE
  testCtlOne 235 (0b011101, 0, 1, 0) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b011101 BNE
  testCtlOne 236 (0b011101, 0, 1, 1) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b011101 BNE
  testCtlOne 237 (0b011101, 1, 0, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b011101 BNE
  testCtlOne 238 (0b011101, 1, 0, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b011101 BNE
  testCtlOne 239 (0b011101, 1, 1, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b011101 BNE
  testCtlOne 240 (0b011101, 1, 1, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b011101 BNE
  testCtlOne 241 (0b011110, 0, 0, 0) $ m [x, x, x, x, 0, 0b011, x, 1, 0b00, 1] -- : op=0b011110 ???
  testCtlOne 242 (0b011110, 0, 0, 1) $ m [x, x, x, x, 0, 0b011, x, 1, 0b00, 1] -- : op=0b011110 ???
  testCtlOne 243 (0b011110, 0, 1, 0) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b011110 ???
  testCtlOne 244 (0b011110, 0, 1, 1) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b011110 ???
  testCtlOne 245 (0b011110, 1, 0, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b011110 ???
  testCtlOne 246 (0b011110, 1, 0, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b011110 ???
  testCtlOne 247 (0b011110, 1, 1, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b011110 ???
  testCtlOne 248 (0b011110, 1, 1, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b011110 ???
  testCtlOne 249 (0b011111, 0, 0, 0) $ m [0b101010, 1, x, 1, 0, 0b000, x, 0, 0b10, 1] -- : op=0b011111 0b0DR
  testCtlOne 250 (0b011111, 0, 0, 1) $ m [0b101010, 1, x, 1, 0, 0b000, x, 0, 0b10, 1] -- : op=0b011111 0b0DR
  testCtlOne 251 (0b011111, 0, 1, 0) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b011111 0b0DR
  testCtlOne 252 (0b011111, 0, 1, 1) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b011111 0b0DR
  testCtlOne 253 (0b011111, 1, 0, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b011111 0b0DR
  testCtlOne 254 (0b011111, 1, 0, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b011111 0b0DR
  testCtlOne 255 (0b011111, 1, 1, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b011111 0b0DR
  testCtlOne 256 (0b011111, 1, 1, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b011111 0b0DR
  testCtlOne 257 (0b100000, 0, 0, 0) $ m [0b010000, 0, 0b0, x, 0, 0b000, 0, 0b0, 0b01, 1] -- : op=0b100000 ADD
  testCtlOne 258 (0b100000, 0, 0, 1) $ m [0b010000, 0, 0b0, x, 0, 0b000, 0, 0b0, 0b01, 1] -- : op=0b100000 ADD
  testCtlOne 259 (0b100000, 0, 1, 0) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b100000 ADD
  testCtlOne 260 (0b100000, 0, 1, 1) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b100000 ADD
  testCtlOne 261 (0b100000, 1, 0, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b100000 ADD
  testCtlOne 262 (0b100000, 1, 0, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b100000 ADD
  testCtlOne 263 (0b100000, 1, 1, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b100000 ADD
  testCtlOne 264 (0b100000, 1, 1, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b100000 ADD
  testCtlOne 265 (0b100001, 0, 0, 0) $ m [0b010001, 0, 0b0, x, 0, 0b000, 0, 0b0, 0b01, 1] -- : op=0b100001 SUB
  testCtlOne 266 (0b100001, 0, 0, 1) $ m [0b010001, 0, 0b0, x, 0, 0b000, 0, 0b0, 0b01, 1] -- : op=0b100001 SUB
  testCtlOne 267 (0b100001, 0, 1, 0) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b100001 SUB
  testCtlOne 268 (0b100001, 0, 1, 1) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b100001 SUB
  testCtlOne 269 (0b100001, 1, 0, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b100001 SUB
  testCtlOne 270 (0b100001, 1, 0, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b100001 SUB
  testCtlOne 271 (0b100001, 1, 1, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b100001 SUB
  testCtlOne 272 (0b100001, 1, 1, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b100001 SUB
  testCtlOne 273 (0b100010, 0, 0, 0) $ m [x, x, x, x, 0, 0b011, x, 1, 0b00, 1] -- : op=0b100010 MU0
  testCtlOne 274 (0b100010, 0, 0, 1) $ m [x, x, x, x, 0, 0b011, x, 1, 0b00, 1] -- : op=0b100010 MU0
  testCtlOne 275 (0b100010, 0, 1, 0) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b100010 MU0
  testCtlOne 276 (0b100010, 0, 1, 1) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b100010 MU0
  testCtlOne 277 (0b100010, 1, 0, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b100010 MU0
  testCtlOne 278 (0b100010, 1, 0, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b100010 MU0
  testCtlOne 279 (0b100010, 1, 1, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b100010 MU0
  testCtlOne 280 (0b100010, 1, 1, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b100010 MU0
  testCtlOne 281 (0b100011, 0, 0, 0) $ m [x, x, x, x, 0, 0b011, x, 1, 0b00, 1] -- : op=0b100011 DIV
  testCtlOne 282 (0b100011, 0, 0, 1) $ m [x, x, x, x, 0, 0b011, x, 1, 0b00, 1] -- : op=0b100011 DIV
  testCtlOne 283 (0b100011, 0, 1, 0) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b100011 DIV
  testCtlOne 284 (0b100011, 0, 1, 1) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b100011 DIV
  testCtlOne 285 (0b100011, 1, 0, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b100011 DIV
  testCtlOne 286 (0b100011, 1, 0, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b100011 DIV
  testCtlOne 287 (0b100011, 1, 1, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b100011 DIV
  testCtlOne 288 (0b100011, 1, 1, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b100011 DIV
  testCtlOne 289 (0b100100, 0, 0, 0) $ m [0b000011, 0, 0b0, x, 0, 0b000, 0, 0b0, 0b01, 1] -- : op=0b100100 CMPEQ
  testCtlOne 290 (0b100100, 0, 0, 1) $ m [0b000011, 0, 0b0, x, 0, 0b000, 0, 0b0, 0b01, 1] -- : op=0b100100 CMPEQ
  testCtlOne 291 (0b100100, 0, 1, 0) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b100100 CMPEQ
  testCtlOne 292 (0b100100, 0, 1, 1) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b100100 CMPEQ
  testCtlOne 293 (0b100100, 1, 0, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b100100 CMPEQ
  testCtlOne 294 (0b100100, 1, 0, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b100100 CMPEQ
  testCtlOne 295 (0b100100, 1, 1, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b100100 CMPEQ
  testCtlOne 296 (0b100100, 1, 1, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b100100 CMPEQ
  testCtlOne 297 (0b100101, 0, 0, 0) $ m [0b000101, 0, 0b0, x, 0, 0b000, 0, 0b0, 0b01, 1] -- : op=0b100101 CMP0T
  testCtlOne 298 (0b100101, 0, 0, 1) $ m [0b000101, 0, 0b0, x, 0, 0b000, 0, 0b0, 0b01, 1] -- : op=0b100101 CMP0T
  testCtlOne 299 (0b100101, 0, 1, 0) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b100101 CMP0T
  testCtlOne 300 (0b100101, 0, 1, 1) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b100101 CMP0T
  testCtlOne 301 (0b100101, 1, 0, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b100101 CMP0T
  testCtlOne 302 (0b100101, 1, 0, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b100101 CMP0T
  testCtlOne 303 (0b100101, 1, 1, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b100101 CMP0T
  testCtlOne 304 (0b100101, 1, 1, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b100101 CMP0T
  testCtlOne 305 (0b100110, 0, 0, 0) $ m [0b000111, 0, 0b0, x, 0, 0b000, 0, 0b0, 0b01, 1] -- : op=0b100110 CMP0E
  testCtlOne 306 (0b100110, 0, 0, 1) $ m [0b000111, 0, 0b0, x, 0, 0b000, 0, 0b0, 0b01, 1] -- : op=0b100110 CMP0E
  testCtlOne 307 (0b100110, 0, 1, 0) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b100110 CMP0E
  testCtlOne 308 (0b100110, 0, 1, 1) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b100110 CMP0E
  testCtlOne 309 (0b100110, 1, 0, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b100110 CMP0E
  testCtlOne 310 (0b100110, 1, 0, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b100110 CMP0E
  testCtlOne 311 (0b100110, 1, 1, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b100110 CMP0E
  testCtlOne 312 (0b100110, 1, 1, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b100110 CMP0E
  testCtlOne 313 (0b100111, 0, 0, 0) $ m [x, x, x, x, 0, 0b011, x, 1, 0b00, 1] -- : op=0b100111 ???
  testCtlOne 314 (0b100111, 0, 0, 1) $ m [x, x, x, x, 0, 0b011, x, 1, 0b00, 1] -- : op=0b100111 ???
  testCtlOne 315 (0b100111, 0, 1, 0) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b100111 ???
  testCtlOne 316 (0b100111, 0, 1, 1) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b100111 ???
  testCtlOne 317 (0b100111, 1, 0, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b100111 ???
  testCtlOne 318 (0b100111, 1, 0, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b100111 ???
  testCtlOne 319 (0b100111, 1, 1, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b100111 ???
  testCtlOne 320 (0b100111, 1, 1, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b100111 ???
  testCtlOne 321 (0b101000, 0, 0, 0) $ m [0b101000, 0, 0b0, x, 0, 0b000, 0, 0b0, 0b01, 1] -- : op=0b101000 AND
  testCtlOne 322 (0b101000, 0, 0, 1) $ m [0b101000, 0, 0b0, x, 0, 0b000, 0, 0b0, 0b01, 1] -- : op=0b101000 AND
  testCtlOne 323 (0b101000, 0, 1, 0) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b101000 AND
  testCtlOne 324 (0b101000, 0, 1, 1) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b101000 AND
  testCtlOne 325 (0b101000, 1, 0, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b101000 AND
  testCtlOne 326 (0b101000, 1, 0, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b101000 AND
  testCtlOne 327 (0b101000, 1, 1, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b101000 AND
  testCtlOne 328 (0b101000, 1, 1, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b101000 AND
  testCtlOne 329 (0b101001, 0, 0, 0) $ m [0b101110, 0, 0b0, x, 0, 0b000, 0, 0b0, 0b01, 1] -- : op=0b101001 OR
  testCtlOne 330 (0b101001, 0, 0, 1) $ m [0b101110, 0, 0b0, x, 0, 0b000, 0, 0b0, 0b01, 1] -- : op=0b101001 OR
  testCtlOne 331 (0b101001, 0, 1, 0) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b101001 OR
  testCtlOne 332 (0b101001, 0, 1, 1) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b101001 OR
  testCtlOne 333 (0b101001, 1, 0, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b101001 OR
  testCtlOne 334 (0b101001, 1, 0, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b101001 OR
  testCtlOne 335 (0b101001, 1, 1, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b101001 OR
  testCtlOne 336 (0b101001, 1, 1, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b101001 OR
  testCtlOne 337 (0b101010, 0, 0, 0) $ m [0b100110, 0, 0b0, x, 0, 0b000, 0, 0b0, 0b01, 1] -- : op=0b101010 XOR
  testCtlOne 338 (0b101010, 0, 0, 1) $ m [0b100110, 0, 0b0, x, 0, 0b000, 0, 0b0, 0b01, 1] -- : op=0b101010 XOR
  testCtlOne 339 (0b101010, 0, 1, 0) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b101010 XOR
  testCtlOne 340 (0b101010, 0, 1, 1) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b101010 XOR
  testCtlOne 341 (0b101010, 1, 0, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b101010 XOR
  testCtlOne 342 (0b101010, 1, 0, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b101010 XOR
  testCtlOne 343 (0b101010, 1, 1, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b101010 XOR
  testCtlOne 344 (0b101010, 1, 1, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b101010 XOR
  testCtlOne 345 (0b101011, 0, 0, 0) $ m [0b101001, 0, 0b0, x, 0, 0b000, 0, 0b0, 0b01, 1] -- : op=0b101011 XNOR
  testCtlOne 346 (0b101011, 0, 0, 1) $ m [0b101001, 0, 0b0, x, 0, 0b000, 0, 0b0, 0b01, 1] -- : op=0b101011 XNOR
  testCtlOne 347 (0b101011, 0, 1, 0) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b101011 XNOR
  testCtlOne 348 (0b101011, 0, 1, 1) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b101011 XNOR
  testCtlOne 349 (0b101011, 1, 0, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b101011 XNOR
  testCtlOne 350 (0b101011, 1, 0, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b101011 XNOR
  testCtlOne 351 (0b101011, 1, 1, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b101011 XNOR
  testCtlOne 352 (0b101011, 1, 1, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b101011 XNOR
  testCtlOne 353 (0b101100, 0, 0, 0) $ m [0b110000, 0, 0b0, x, 0, 0b000, 0, 0b0, 0b01, 1] -- : op=0b101100 S10
  testCtlOne 354 (0b101100, 0, 0, 1) $ m [0b110000, 0, 0b0, x, 0, 0b000, 0, 0b0, 0b01, 1] -- : op=0b101100 S10
  testCtlOne 355 (0b101100, 0, 1, 0) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b101100 S10
  testCtlOne 356 (0b101100, 0, 1, 1) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b101100 S10
  testCtlOne 357 (0b101100, 1, 0, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b101100 S10
  testCtlOne 358 (0b101100, 1, 0, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b101100 S10
  testCtlOne 359 (0b101100, 1, 1, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b101100 S10
  testCtlOne 360 (0b101100, 1, 1, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b101100 S10
  testCtlOne 361 (0b101101, 0, 0, 0) $ m [0b110001, 0, 0b0, x, 0, 0b000, 0, 0b0, 0b01, 1] -- : op=0b101101 S1R
  testCtlOne 362 (0b101101, 0, 0, 1) $ m [0b110001, 0, 0b0, x, 0, 0b000, 0, 0b0, 0b01, 1] -- : op=0b101101 S1R
  testCtlOne 363 (0b101101, 0, 1, 0) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b101101 S1R
  testCtlOne 364 (0b101101, 0, 1, 1) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b101101 S1R
  testCtlOne 365 (0b101101, 1, 0, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b101101 S1R
  testCtlOne 366 (0b101101, 1, 0, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b101101 S1R
  testCtlOne 367 (0b101101, 1, 1, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b101101 S1R
  testCtlOne 368 (0b101101, 1, 1, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b101101 S1R
  testCtlOne 369 (0b101110, 0, 0, 0) $ m [0b110011, 0, 0b0, x, 0, 0b000, 0, 0b0, 0b01, 1] -- : op=0b101110 SRA
  testCtlOne 370 (0b101110, 0, 0, 1) $ m [0b110011, 0, 0b0, x, 0, 0b000, 0, 0b0, 0b01, 1] -- : op=0b101110 SRA
  testCtlOne 371 (0b101110, 0, 1, 0) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b101110 SRA
  testCtlOne 372 (0b101110, 0, 1, 1) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b101110 SRA
  testCtlOne 373 (0b101110, 1, 0, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b101110 SRA
  testCtlOne 374 (0b101110, 1, 0, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b101110 SRA
  testCtlOne 375 (0b101110, 1, 1, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b101110 SRA
  testCtlOne 376 (0b101110, 1, 1, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b101110 SRA
  testCtlOne 377 (0b101111, 0, 0, 0) $ m [x, x, x, x, 0, 0b011, x, 1, 0b00, 1] -- : op=0b101111 ???
  testCtlOne 378 (0b101111, 0, 0, 1) $ m [x, x, x, x, 0, 0b011, x, 1, 0b00, 1] -- : op=0b101111 ???
  testCtlOne 379 (0b101111, 0, 1, 0) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b101111 ???
  testCtlOne 380 (0b101111, 0, 1, 1) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b101111 ???
  testCtlOne 381 (0b101111, 1, 0, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b101111 ???
  testCtlOne 382 (0b101111, 1, 0, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b101111 ???
  testCtlOne 383 (0b101111, 1, 1, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b101111 ???
  testCtlOne 384 (0b101111, 1, 1, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b101111 ???
  testCtlOne 385 (0b110000, 0, 0, 0) $ m [0b010000, 0, 1, x, 0, 0b000, x, 0, 0b01, 1] -- : op=0b110000 ADDC
  testCtlOne 386 (0b110000, 0, 0, 1) $ m [0b010000, 0, 1, x, 0, 0b000, x, 0, 0b01, 1] -- : op=0b110000 ADDC
  testCtlOne 387 (0b110000, 0, 1, 0) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b110000 ADDC
  testCtlOne 388 (0b110000, 0, 1, 1) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b110000 ADDC
  testCtlOne 389 (0b110000, 1, 0, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b110000 ADDC
  testCtlOne 390 (0b110000, 1, 0, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b110000 ADDC
  testCtlOne 391 (0b110000, 1, 1, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b110000 ADDC
  testCtlOne 392 (0b110000, 1, 1, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b110000 ADDC
  testCtlOne 393 (0b110001, 0, 0, 0) $ m [0b010001, 0, 1, x, 0, 0b000, x, 0, 0b01, 1] -- : op=0b110001 SUBC
  testCtlOne 394 (0b110001, 0, 0, 1) $ m [0b010001, 0, 1, x, 0, 0b000, x, 0, 0b01, 1] -- : op=0b110001 SUBC
  testCtlOne 395 (0b110001, 0, 1, 0) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b110001 SUBC
  testCtlOne 396 (0b110001, 0, 1, 1) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b110001 SUBC
  testCtlOne 397 (0b110001, 1, 0, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b110001 SUBC
  testCtlOne 398 (0b110001, 1, 0, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b110001 SUBC
  testCtlOne 399 (0b110001, 1, 1, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b110001 SUBC
  testCtlOne 400 (0b110001, 1, 1, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b110001 SUBC
  testCtlOne 401 (0b110010, 0, 0, 0) $ m [x, x, x, x, 0, 0b011, x, 1, 0b00, 1] -- : op=0b110010 MU0C
  testCtlOne 402 (0b110010, 0, 0, 1) $ m [x, x, x, x, 0, 0b011, x, 1, 0b00, 1] -- : op=0b110010 MU0C
  testCtlOne 403 (0b110010, 0, 1, 0) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b110010 MU0C
  testCtlOne 404 (0b110010, 0, 1, 1) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b110010 MU0C
  testCtlOne 405 (0b110010, 1, 0, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b110010 MU0C
  testCtlOne 406 (0b110010, 1, 0, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b110010 MU0C
  testCtlOne 407 (0b110010, 1, 1, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b110010 MU0C
  testCtlOne 408 (0b110010, 1, 1, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b110010 MU0C
  testCtlOne 409 (0b110011, 0, 0, 0) $ m [x, x, x, x, 0, 0b011, x, 1, 0b00, 1] -- : op=0b110011 DIVC
  testCtlOne 410 (0b110011, 0, 0, 1) $ m [x, x, x, x, 0, 0b011, x, 1, 0b00, 1] -- : op=0b110011 DIVC
  testCtlOne 411 (0b110011, 0, 1, 0) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b110011 DIVC
  testCtlOne 412 (0b110011, 0, 1, 1) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b110011 DIVC
  testCtlOne 413 (0b110011, 1, 0, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b110011 DIVC
  testCtlOne 414 (0b110011, 1, 0, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b110011 DIVC
  testCtlOne 415 (0b110011, 1, 1, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b110011 DIVC
  testCtlOne 416 (0b110011, 1, 1, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b110011 DIVC
  testCtlOne 417 (0b110100, 0, 0, 0) $ m [0b000011, 0, 1, x, 0, 0b000, x, 0, 0b01, 1] -- : op=0b110100 CMPEQC
  testCtlOne 418 (0b110100, 0, 0, 1) $ m [0b000011, 0, 1, x, 0, 0b000, x, 0, 0b01, 1] -- : op=0b110100 CMPEQC
  testCtlOne 419 (0b110100, 0, 1, 0) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b110100 CMPEQC
  testCtlOne 420 (0b110100, 0, 1, 1) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b110100 CMPEQC
  testCtlOne 421 (0b110100, 1, 0, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b110100 CMPEQC
  testCtlOne 422 (0b110100, 1, 0, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b110100 CMPEQC
  testCtlOne 423 (0b110100, 1, 1, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b110100 CMPEQC
  testCtlOne 424 (0b110100, 1, 1, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b110100 CMPEQC
  testCtlOne 425 (0b110101, 0, 0, 0) $ m [0b000101, 0, 1, x, 0, 0b000, x, 0, 0b01, 1] -- : op=0b110101 CMP0TC
  testCtlOne 426 (0b110101, 0, 0, 1) $ m [0b000101, 0, 1, x, 0, 0b000, x, 0, 0b01, 1] -- : op=0b110101 CMP0TC
  testCtlOne 427 (0b110101, 0, 1, 0) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b110101 CMP0TC
  testCtlOne 428 (0b110101, 0, 1, 1) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b110101 CMP0TC
  testCtlOne 429 (0b110101, 1, 0, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b110101 CMP0TC
  testCtlOne 430 (0b110101, 1, 0, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b110101 CMP0TC
  testCtlOne 431 (0b110101, 1, 1, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b110101 CMP0TC
  testCtlOne 432 (0b110101, 1, 1, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b110101 CMP0TC
  testCtlOne 433 (0b110110, 0, 0, 0) $ m [0b000111, 0, 1, x, 0, 0b000, x, 0, 0b01, 1] -- : op=0b110110 CMP0EC
  testCtlOne 434 (0b110110, 0, 0, 1) $ m [0b000111, 0, 1, x, 0, 0b000, x, 0, 0b01, 1] -- : op=0b110110 CMP0EC
  testCtlOne 435 (0b110110, 0, 1, 0) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b110110 CMP0EC
  testCtlOne 436 (0b110110, 0, 1, 1) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b110110 CMP0EC
  testCtlOne 437 (0b110110, 1, 0, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b110110 CMP0EC
  testCtlOne 438 (0b110110, 1, 0, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b110110 CMP0EC
  testCtlOne 439 (0b110110, 1, 1, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b110110 CMP0EC
  testCtlOne 440 (0b110110, 1, 1, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b110110 CMP0EC
  testCtlOne 441 (0b110111, 0, 0, 0) $ m [x, x, x, x, 0, 0b011, x, 1, 0b00, 1] -- : op=0b110111 ???
  testCtlOne 442 (0b110111, 0, 0, 1) $ m [x, x, x, x, 0, 0b011, x, 1, 0b00, 1] -- : op=0b110111 ???
  testCtlOne 443 (0b110111, 0, 1, 0) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b110111 ???
  testCtlOne 444 (0b110111, 0, 1, 1) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b110111 ???
  testCtlOne 445 (0b110111, 1, 0, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b110111 ???
  testCtlOne 446 (0b110111, 1, 0, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b110111 ???
  testCtlOne 447 (0b110111, 1, 1, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b110111 ???
  testCtlOne 448 (0b110111, 1, 1, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b110111 ???
  testCtlOne 449 (0b111000, 0, 0, 0) $ m [0b101000, 0, 1, x, 0, 0b000, x, 0, 0b01, 1] -- : op=0b111000 ANDC
  testCtlOne 450 (0b111000, 0, 0, 1) $ m [0b101000, 0, 1, x, 0, 0b000, x, 0, 0b01, 1] -- : op=0b111000 ANDC
  testCtlOne 451 (0b111000, 0, 1, 0) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b111000 ANDC
  testCtlOne 452 (0b111000, 0, 1, 1) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b111000 ANDC
  testCtlOne 453 (0b111000, 1, 0, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b111000 ANDC
  testCtlOne 454 (0b111000, 1, 0, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b111000 ANDC
  testCtlOne 455 (0b111000, 1, 1, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b111000 ANDC
  testCtlOne 456 (0b111000, 1, 1, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b111000 ANDC
  testCtlOne 457 (0b111001, 0, 0, 0) $ m [0b101110, 0, 1, x, 0, 0b000, x, 0, 0b01, 1] -- : op=0b111001 ORC
  testCtlOne 458 (0b111001, 0, 0, 1) $ m [0b101110, 0, 1, x, 0, 0b000, x, 0, 0b01, 1] -- : op=0b111001 ORC
  testCtlOne 459 (0b111001, 0, 1, 0) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b111001 ORC
  testCtlOne 460 (0b111001, 0, 1, 1) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b111001 ORC
  testCtlOne 461 (0b111001, 1, 0, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b111001 ORC
  testCtlOne 462 (0b111001, 1, 0, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b111001 ORC
  testCtlOne 463 (0b111001, 1, 1, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b111001 ORC
  testCtlOne 464 (0b111001, 1, 1, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b111001 ORC
  testCtlOne 465 (0b111010, 0, 0, 0) $ m [0b100110, 0, 1, x, 0, 0b000, x, 0, 0b01, 1] -- : op=0b111010 XORC
  testCtlOne 466 (0b111010, 0, 0, 1) $ m [0b100110, 0, 1, x, 0, 0b000, x, 0, 0b01, 1] -- : op=0b111010 XORC
  testCtlOne 467 (0b111010, 0, 1, 0) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b111010 XORC
  testCtlOne 468 (0b111010, 0, 1, 1) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b111010 XORC
  testCtlOne 469 (0b111010, 1, 0, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b111010 XORC
  testCtlOne 470 (0b111010, 1, 0, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b111010 XORC
  testCtlOne 471 (0b111010, 1, 1, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b111010 XORC
  testCtlOne 472 (0b111010, 1, 1, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b111010 XORC
  testCtlOne 473 (0b111011, 0, 0, 0) $ m [0b101001, 0, 1, x, 0, 0b000, x, 0, 0b01, 1] -- : op=0b111011 XNORC
  testCtlOne 474 (0b111011, 0, 0, 1) $ m [0b101001, 0, 1, x, 0, 0b000, x, 0, 0b01, 1] -- : op=0b111011 XNORC
  testCtlOne 475 (0b111011, 0, 1, 0) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b111011 XNORC
  testCtlOne 476 (0b111011, 0, 1, 1) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b111011 XNORC
  testCtlOne 477 (0b111011, 1, 0, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b111011 XNORC
  testCtlOne 478 (0b111011, 1, 0, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b111011 XNORC
  testCtlOne 479 (0b111011, 1, 1, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b111011 XNORC
  testCtlOne 480 (0b111011, 1, 1, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b111011 XNORC
  testCtlOne 481 (0b111100, 0, 0, 0) $ m [0b110000, 0, 1, x, 0, 0b000, x, 0, 0b01, 1] -- : op=0b111100 S10C
  testCtlOne 482 (0b111100, 0, 0, 1) $ m [0b110000, 0, 1, x, 0, 0b000, x, 0, 0b01, 1] -- : op=0b111100 S10C
  testCtlOne 483 (0b111100, 0, 1, 0) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b111100 S10C
  testCtlOne 484 (0b111100, 0, 1, 1) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b111100 S10C
  testCtlOne 485 (0b111100, 1, 0, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b111100 S10C
  testCtlOne 486 (0b111100, 1, 0, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b111100 S10C
  testCtlOne 487 (0b111100, 1, 1, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b111100 S10C
  testCtlOne 488 (0b111100, 1, 1, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b111100 S10C
  testCtlOne 489 (0b111101, 0, 0, 0) $ m [0b110001, 0, 1, x, 0, 0b000, x, 0, 0b01, 1] -- : op=0b111101 S1RC
  testCtlOne 490 (0b111101, 0, 0, 1) $ m [0b110001, 0, 1, x, 0, 0b000, x, 0, 0b01, 1] -- : op=0b111101 S1RC
  testCtlOne 491 (0b111101, 0, 1, 0) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b111101 S1RC
  testCtlOne 492 (0b111101, 0, 1, 1) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b111101 S1RC
  testCtlOne 493 (0b111101, 1, 0, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b111101 S1RC
  testCtlOne 494 (0b111101, 1, 0, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b111101 S1RC
  testCtlOne 495 (0b111101, 1, 1, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b111101 S1RC
  testCtlOne 496 (0b111101, 1, 1, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b111101 S1RC
  testCtlOne 497 (0b111110, 0, 0, 0) $ m [0b110011, 0, 1, x, 0, 0b000, x, 0, 0b01, 1] -- : op=0b111110 SRAC
  testCtlOne 498 (0b111110, 0, 0, 1) $ m [0b110011, 0, 1, x, 0, 0b000, x, 0, 0b01, 1] -- : op=0b111110 SRAC
  testCtlOne 499 (0b111110, 0, 1, 0) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b111110 SRAC
  testCtlOne 500 (0b111110, 0, 1, 1) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b111110 SRAC
  testCtlOne 501 (0b111110, 1, 0, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b111110 SRAC
  testCtlOne 502 (0b111110, 1, 0, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b111110 SRAC
  testCtlOne 503 (0b111110, 1, 1, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b111110 SRAC
  testCtlOne 504 (0b111110, 1, 1, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b111110 SRAC
  testCtlOne 505 (0b111111, 0, 0, 0) $ m [x, x, x, x, 0, 0b011, x, 1, 0b00, 1] -- : op=0b111111 ???
  testCtlOne 506 (0b111111, 0, 0, 1) $ m [x, x, x, x, 0, 0b011, x, 1, 0b00, 1] -- : op=0b111111 ???
  testCtlOne 507 (0b111111, 0, 1, 0) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b111111 ???
  testCtlOne 508 (0b111111, 0, 1, 1) $ m [x, x, x, x, 0, 0b100, x, 1, 0b00, 1] -- : op=0b111111 ???
  testCtlOne 509 (0b111111, 1, 0, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b111111 ???
  testCtlOne 510 (0b111111, 1, 0, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b111111 ???
  testCtlOne 511 (0b111111, 1, 1, 0) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b111111 ???
  testCtlOne 512 (0b111111, 1, 1, 1) $ m [x, x, x, x, 0, x, x, x, x, x] -- : op=0b111111 ???
