{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeFamilies #-}
module ControlLogic where

import CLaSH.Prelude
import CLaSH.Sized.Vector
import Data.Bits


-- The goal of this project is to create a easy to modify Beta

type U32 = Unsigned 32
type SU32 = Signal U32

type U1 = Signal (Unsigned 1)

type S a = Signal a

type Sig n = Signal (Unsigned n)


ctlRom = id

--
ctl :: BitVector 5 -> Bit -> Bit -> Bit -> (BitVector 2, Bit)
ctl op irq reset z =
  let out = ctlRom op
      -- pcSel = pcSel op z irq out 
      wdel = if irq == 1
             then pack (0 :: Unsigned 2)
             else slice d1 d0 out
      werf = if irq == 1
             then 1
             else lsb out
  in (wdel, werf)

deadbeef :: BitVector 32
deadbeef = pack (0xDEADBEEF :: Unsigned 32)
       -- in slice d7 d0 deadbeef

inc4 = (+4)
topEntity = ctl



