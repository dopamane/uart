{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE NoImplicitPrelude #-}

module Hardware.UART (TX(..),TXI,TXCmd(..),TXO(..),txS,txT) where

import Clash.Prelude
import Data.Word

data TX = TX{txIdx::Index 10,txBaud::Word16,txBuf::Maybe (BitVector 10),txCtr::Word16}
  deriving (Eq,Generic,NFDataX,Show)
type TXI = Maybe TXCmd
newtype TXCmd = TXSend Word8
newtype TXO = TXO{txDat::Bit} deriving (Eq,Show)

txS :: HiddenClockResetEnable dom => Word16 -> Signal dom TXI -> Signal dom TXO
txS baud = mealy txT $ TX 0 baud Nothing 0

txT :: TX -> TXI -> (TX,TXO)
txT s@TX{txBuf=Nothing} Nothing = (s,TXO 1)
txT s@TX{txBuf=Nothing} (Just (TXSend b)) = (s{txBuf=Just frame,txCtr=0},TXO 1)
  where frame = (1 :: BitVector 1) ++# pack b ++# (0 :: BitVector 1)
txT s@TX{txBuf=Just buf} _ -- TODO handle overrun
  | txIdx s == maxBound && txCtr s == txBaud s = (s{txIdx=0,txBuf=Nothing,txCtr=0},o)
  | txCtr s == txBaud s = (s{txIdx=txIdx s+1,txBuf=Just$buf`shiftR`1,txCtr=0},o)
  | otherwise = (s{txCtr=txCtr s+1},o)
  where
    o = TXO $ lsb buf
