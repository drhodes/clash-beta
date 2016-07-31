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

module Types where

import           CLaSH.Prelude
import           CLaSH.Sized.Internal.BitVector
-- import CLaSH.Sized.Vector
-- import qualified CLaSH.Sized.Vector as CSV
-- import qualified CLaSH.Sized.Internal.BitVector as B
-- import qualified Data.List as DL
-- import CLaSH.Signal.Internal
-- import CLaSH.Signal.Explicit

type Word32 = BitVector 32

data Arith = Arith { arithSum :: Word32
                   , arithZ :: Bit
                   , arithV :: Bit
                   , arithN :: Bit
                   } deriving (Show, Eq)
