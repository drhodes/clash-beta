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

module Types where

import           CLaSH.Prelude
import           CLaSH.Sized.Internal.BitVector
import qualified Prelude
import           Control.Monad.State

-- import CLaSH.Sized.Vector
-- import qualified CLaSH.Sized.Vector as CSV
-- import qualified CLaSH.Sized.Internal.BitVector as B
-- import qualified Data.List as DL
-- import CLaSH.Signal.Internal
-- import CLaSH.Signal.Explicit
import qualified Data.List as DL
import           Text.Printf
  
type Word32 = BitVector 32

data Arith = Arith { arithSum :: Word32
                   , arithZ :: Bit
                   , arithV :: Bit
                   , arithN :: Bit
                   } deriving (Show, Eq)


data ControlOut = ControlOut { coutALUFN :: BitVector 6
                             , coutASel :: Bit
                             , coutBSel :: Bit
                             , coutMOE :: Bit
                             , coutMWR :: Bit
                             , coutPCSEL :: BitVector 3
                             , coutRA2SEL :: Bit
                             , coutWASEL :: Bit
                             , coutWDSEL :: BitVector 2
                             , coutWERF :: Bit
                             } deriving (Eq)
                                        
instance Show ControlOut where
  show (ControlOut alufn asel bsel moe mwr pcsel ra2sel wasel wdsel werf) =
    DL.concat [ "<CTL alufn:" , show alufn
              , " asel:" , show asel
              , " bsel:" , show bsel
              , " moe:" , show moe
              , " mwr:" , show mwr
              , " pcsel:" , show pcsel
              , " ra2sel:" , show ra2sel
              , " wasel:" , show wasel
              , " wdsel:" , show wdsel
              , " werf:" , show werf
              , ">"
              ]

data RomOut = RomOut (BitVector 6) Bit Bit Bit Bit (BitVector 3) Bit Bit (BitVector 2) Bit
              deriving Eq

instance Show RomOut where
  show (RomOut alufn asel bsel moe mwr pcsel ra2sel wasel wdsel werf) =
    DL.concat [ "<ROM alufn:" , show alufn
              , " asel:" , show asel
              , " bsel:" , show bsel
              , " moe:" , show moe
              , " mwr:" , show mwr
              , " pcsel:" , show pcsel
              , " ra2sel:" , show ra2sel
              , " wasel:" , show wasel
              , " wdsel:" , show wdsel
              , " werf:" , show werf
              , ">"
              ]

-- data ProgramCounter = ProgramCounter { pcPC :: Word32
--                                      , pcInc :: Word32
--                                      , pcOffset :: Word32
--                                      } deriving (Eq, Lift)
-- type ProgramCounter = (Word32, Word32, Word32)


-- instance Show ProgramCounter where
--     show (x, y, z) = let f n = printf "0x%08x" (fromIntegral n :: Integer)
--                      in DL.concat ["<PC ", f x, " ", f y, " ", f z, ">"]

type PcRegister = Word32



asStateM :: (i -> State s o) -> s -> (Signal i -> Signal o)
asStateM f i = mealy g i
  where
    g s x = let (o,s') = runState (f x) s
            in  (s',o)
