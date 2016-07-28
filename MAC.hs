{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE DataKinds #-}
module MAC where

import CLaSH.Prelude
import CLaSH.Sized.Vector
import Data.Bits

type U32 = Unsigned 32
type SU32 = Signal U32

type U1 = Signal (Unsigned 1)

type S a = Signal a

type Sig n = Signal (Unsigned n)

inc4 = (+4)

foo :: U32 -> U32
foo = inc4 

cla :: SU32 -> SU32 -> Bit -> Signal (U32, U32, U32)
cla a b cin = let s = xor (fromIntegral cin) (xor a b)
                  p = xor a b
                  g = a .&. b
              in bundle (s, p, g)

topEntity :: U32 -> U32                 
topEntity = inc4

temp :: Vec 5 (Signed 8)
temp =  $(v [1::Signed 8,2,3,4,5])

alu :: SU32 -> SU32 -> Sig 5
alu a b fn = case fn of
    
  
