{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE BinaryLiterals #-}

module Example where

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
import Control.Monad.State

data PcRegister = Reg Word32

seqCount :: Bit -> State PcRegister Word32
seqCount reset = do
  (Reg lastVal) <- get
  
  case reset of 
    1 -> put $ Reg 0
    0 -> put $ Reg (lastVal + 4)
         
  return lastVal

asStateM :: (i -> State s o) -> s -> (Signal i -> Signal o)
asStateM f i = mealy g i
  where
    g s x = let (o,s') = runState (f x) s
            in  (s',o)
  
seqCountS = asStateM seqCount (Reg 0)


--temp = simulate seqCountS $ [1] DL.++ (DL.repeat 0)

testInput :: Signal Bit
testInput = stimuliGenerator $(v [0::Bit,0,0,0,0])

expectedOutput :: Signal Word32 -> Signal Bool
expectedOutput = outputVerifier $(v [0::Word32, 4, 8, 12, 16])



topEntity = seqCountS
