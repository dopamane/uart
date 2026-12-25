{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE NoImplicitPrelude #-}

module Hardware.UART (TX(..)) where

import Clash.Prelude
import Data.Word

data TX = TX{txIdx::Index 10,txBaud::Index 625,txBuf::Maybe (BitVector 10)}
  deriving (Eq,Generic,NFDataX,Show)
type TXI = Maybe Word8
type TXO = Bit

txS :: HiddenClockResetEnable dom => TX -> Signal dom TXI -> Signal dom TXO
txS = mealy txT

txT :: TX -> Maybe Word8 -> (TX,Bit)
txT _ _ = (undefined,undefined)
