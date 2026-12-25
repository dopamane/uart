{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE NoImplicitPrelude #-}

module Hardware.UART (TX(..),TXI,TXCmd(..),TXO(..),txS,txT) where

import Clash.Prelude
import Data.Word

data TX = TX{txIdx::Index 10,txBaud::Word16,txBuf::Maybe (BitVector 10),txFault::Word8}
  deriving (Eq,Generic,NFDataX,Show)
type TXI = Maybe TXCmd
data TXCmd = TXSend Word8
data TXO = TXO{txDat::Bit}

txS :: HiddenClockResetEnable dom => Word16 -> Signal dom TXI -> Signal dom TXO
txS baud = mealy txT $ TX 0 baud Nothing 0

txT :: TX -> TXI -> (TX,TXO)
txT s@TX{txBuf=Nothing} (Just (TXSend b)) = (s{txBuf=Just frame},TXO 1)
  where frame = (1 :: BitVector 1) ++# pack b ++# (0 :: BitVector 1)
