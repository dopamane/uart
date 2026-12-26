{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE NoImplicitPrelude #-}

-- | [UART](https://en.wikipedia.org/wiki/Universal_asynchronous_receiver-transmitter)
module Hardware.UART (UARTI(..),UARTO(..),uart,TX(..),TXI(..),TXO(..),txS,txT
  ,RX(..),RXFsm(..),RXI(..),RXO(..),rxS,rxT) where

import Clash.Prelude
import Data.Maybe
import Data.Word

-- | txClear overflow, baudM set rate, rxClearStart flag, rxClearStop flag
data UARTI=UARTI{txWord::Maybe Word8,txClear::Bool,baudM::Maybe Word16
  ,rxBit::Bit,rxClearStart::Bool,rxClearStop::Bool}deriving(Eq,Generic,NFDataX,Show)
-- | txFlag overflow, rxStart flag false start, rxStop flag invalid stop
data UARTO=UARTO{txBit::Bit,txFlag::Bool,txReady::Bool,rxWord::Maybe Word8
  ,rxStart::Bool,rxStop::Bool} deriving (Eq,Generic,NFDataX,Show)

-- | uart transceiver with baud
uart :: HiddenClockResetEnable dom => Word16 -> Signal dom UARTI -> Signal dom UARTO
uart baud i = UARTO<$>fmap txDat txo<*>fmap txOvr txo<*>fmap txRdy txo
  <*>fmap rxWrd rxo<*>fmap rxStrt rxo<*>fmap rxStp rxo
  where
    txo = txS baud$TXI<$>txWord`fmap`i<*>txClear`fmap`i<*>baudM`fmap`i
    rxo = rxS baud$RXI<$>rxBit`fmap`i<*>rxClearStart`fmap`i<*>rxClearStop`fmap`i
      <*>baudM`fmap`i

data TX = TX{txIdx::Index 10,txBaud::Word16,txBuf::Maybe (BitVector 10),txCtr::Word16
  ,txDrp::Bool}
  deriving (Eq,Generic,NFDataX,Show)
-- | data word,clear flag,set baud (resets tx)
data TXI =TXI{txWrd::Maybe Word8,txClr::Bool,txBaudM::Maybe Word16} deriving (Eq,Generic,NFDataX,Show)
-- | data bit, overflow flag,ready
data TXO = TXO{txDat::Bit,txOvr::Bool,txRdy::Bool} deriving (Eq,Generic,NFDataX,Show)

txS :: HiddenClockResetEnable dom => Word16 -> Signal dom TXI -> Signal dom TXO
txS baud = mealy txT $ TX 0 baud Nothing 0 False

txT :: TX -> TXI -> (TX,TXO)
txT s@TX{txBuf=Nothing} TXI{txWrd=Nothing,txClr=clr,txBaudM=bdM} =
  (s{txDrp=not clr&&txDrp s,txBaud=fromMaybe (txBaud s) bdM},TXO 1 (txDrp s) True)
txT s@TX{txBuf=Nothing} TXI{txWrd=Just b,txClr=clr,txBaudM=bdM} =
  (s{txBuf=Just frame,txCtr=0,txDrp=not clr&&txDrp s,txBaud=fromMaybe (txBaud s) bdM},TXO 1 (txDrp s) True)
  where frame = (1 :: BitVector 1) ++# pack b ++# (0 :: BitVector 1)
txT s@TX{txBuf=Just buf} TXI{txWrd=wM,txClr=clr,txBaudM=bdM} = case bdM of
  Just bd -> (s{txBaud=bd,txBuf=Nothing,txDrp=d},o)
  Nothing
    | txCtr s /=txBaud s-> (s{txCtr=txCtr s+1,txDrp=d},o)
    | txIdx s /= maxBound-> (s{txIdx=txIdx s+1,txBuf=Just$buf`shiftR`1,txCtr=0,txDrp=d},o)
    | otherwise-> (s{txIdx=0,txBuf=Nothing,txCtr=0,txDrp=d},o)
  where
    o = TXO (lsb buf) (txDrp s) False
    d = not clr && (isJust wM || txDrp s)

data RX=RX{rxFsm::RXFsm,rxIdx::Index 8,rxBaud::Word16,rxCtr::Word16
  ,rxBuf::Vec 8 Bit,rxStrtFlg::Bool,rxStpFlg::Bool} deriving (Eq,Generic,NFDataX,Show)
data RXFsm=RXIdle|RXStart|RXRecv|RXStop deriving (Eq,Generic,NFDataX,Show)
-- | data bit,clear start flag,clear stop flag
data RXI=RXI{rxDat::Bit,rxClrStrt::Bool,rxClrStp::Bool,rxBaudM::Maybe Word16}
  deriving(Eq,Generic,NFDataX,Show)
-- | data word,start flag,stop flag
data RXO=RXO{rxWrd::Maybe Word8,rxStrt::Bool,rxStp::Bool} deriving (Eq,Generic,NFDataX,Show)

rxS :: HiddenClockResetEnable dom => Word16 -> Signal dom RXI -> Signal dom RXO
rxS baud = mealy rxT $ RX RXIdle 0 baud 0 (replicate d8 0) False False

rxT :: RX -> RXI -> (RX,RXO)
rxT s i = (rxFsmT s' i,rxO s i)
  where
    s' = setStopFlag i $ setStartFlag i s

rxFsmT :: RX -> RXI -> RX
rxFsmT s@RX{rxFsm=RXIdle} i
  | rxDat i == low = s{rxFsm=RXStart,rxCtr=1,rxBaud=baud}
  | otherwise = s{rxBaud=baud}
  where
    baud=fromMaybe (rxBaud s) $ rxBaudM i
rxFsmT s RXI{rxBaudM=Just b}=s{rxFsm=RXIdle,rxBaud=b} -- baud reset
rxFsmT s@RX{rxFsm=RXStart} i
  | rxDat i /= low = s{rxFsm=RXIdle} -- false start
  | rxCtr s /= rxBaud s`div`2 = s{rxCtr=rxCtr s+1}
  | otherwise = s{rxFsm=RXRecv,rxIdx=0,rxCtr=0}
rxFsmT s@RX{rxFsm=RXRecv} i
  | rxCtr s/=rxBaud s=s{rxCtr=rxCtr s+1}
  | rxIdx s/=maxBound=s{rxIdx=rxIdx s+1,rxCtr=0,rxBuf=rxDat i+>>rxBuf s}
  | otherwise=s{rxFsm=RXStop,rxCtr=0,rxBuf=rxDat i+>>rxBuf s}
rxFsmT s@RX{rxFsm=RXStop} _
  | rxCtr s/=rxBaud s=s{rxCtr=rxCtr s+1}
  | otherwise = s{rxFsm=RXIdle}

setStartFlag :: RXI -> RX -> RX
setStartFlag i s@RX{rxFsm=RXStart} | rxDat i/=low=s{rxStrtFlg=not$rxClrStrt i} -- false start
setStartFlag i s = s{rxStrtFlg=not (rxClrStrt i) && rxStrtFlg s}

setStopFlag :: RXI -> RX -> RX
setStopFlag i s@RX{rxFsm=RXStop} | rxCtr s==rxBaud s && rxDat i/=high= -- invalid stop
  s{rxStpFlg=not$rxClrStp i}
setStopFlag i s =s{rxStpFlg=not (rxClrStp i)&&rxStpFlg s}

rxO :: RX -> RXI -> RXO
rxO s@RX{rxFsm=RXStop} i | rxCtr s==rxBaud s && rxDat i==high =
  RXO (Just$unpack$v2bv$rxBuf s) (rxStrtFlg s)$rxStpFlg s
rxO s _ = RXO Nothing (rxStrtFlg s)$rxStpFlg s
