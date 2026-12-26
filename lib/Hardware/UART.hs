{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE NoImplicitPrelude #-}

-- | [UART](https://en.wikipedia.org/wiki/Universal_asynchronous_receiver-transmitter)
module Hardware.UART (UARTI,UARTO,uart,TX(..),TXI(..),TXO(..),txS,txT
  ,RX(..),RXFsm(..),RXI(..),RXO(..),rxS,rxT) where

import Clash.Prelude
import Data.Maybe
import Data.Word

type UARTI=(TXI,RXI)
type UARTO=(TXO,RXO)

-- | uart transceiver with baud
uart :: HiddenClockResetEnable dom => Word16 -> Signal dom UARTI -> Signal dom UARTO
uart baud i = (,) <$> txo <*> rxo
  where
    txo = txS baud $ fst <$> i
    rxo = rxS baud $ snd <$> i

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
data RXI=RXI{rxDat::Bit,rxClrStrt::Bool,rxClrStp::Bool}deriving(Eq,Generic,NFDataX,Show)
-- | data word,start flag,stop flag
data RXO=RXO{rxWrd::Maybe Word8,rxStrt::Bool,rxStp::Bool} deriving (Eq,Generic,NFDataX,Show)

rxS :: HiddenClockResetEnable dom => Word16 -> Signal dom RXI -> Signal dom RXO
rxS baud = mealy rxT $ RX RXIdle 0 baud 0 (replicate d8 0) False False

rxT :: RX -> RXI -> (RX,RXO)
rxT s@RX{rxFsm=RXIdle} i
  | rxDat i == low = (s{rxFsm=RXStart,rxCtr=1,rxStrtFlg=startFlag s i,rxStpFlg=stopFlag s i},rxoNone s)
  | otherwise = (s{rxStrtFlg=startFlag s i,rxStpFlg=stopFlag s i},rxoNone s)
rxT s@RX{rxFsm=RXStart} i
  | rxDat i /= low = (s{rxFsm=RXIdle,rxStrtFlg=not$rxClrStrt i,rxStpFlg=stopFlag s i},rxoNone s) -- false start
  | rxCtr s /= rxBaud s`div`2 = (s{rxCtr=rxCtr s+1,rxStrtFlg=startFlag s i,rxStpFlg=stopFlag s i},rxoNone s)
  | otherwise = (s{rxFsm=RXRecv,rxIdx=0,rxCtr=0,rxStrtFlg=startFlag s i,rxStpFlg=stopFlag s i},rxoNone s)
rxT s@RX{rxFsm=RXRecv} i
  | rxCtr s/=rxBaud s=(s{rxCtr=rxCtr s+1,rxStrtFlg=startFlag s i,rxStpFlg=stopFlag s i},rxoNone s)
  | rxIdx s/=maxBound=(s{rxIdx=rxIdx s+1,rxCtr=0,rxBuf=rxDat i+>>rxBuf s,rxStrtFlg=startFlag s i,rxStpFlg=stopFlag s i},rxoNone s)
  | otherwise=(s{rxFsm=RXStop,rxCtr=0,rxBuf=rxDat i+>>rxBuf s,rxStrtFlg=startFlag s i,rxStpFlg=stopFlag s i},rxoNone s)
rxT s@RX{rxFsm=RXStop} i
  | rxCtr s/=rxBaud s=(s{rxCtr=rxCtr s+1,rxStrtFlg=startFlag s i,rxStpFlg=stopFlag s i},rxoNone s)
  | rxDat i /= high = (s{rxFsm=RXIdle,rxStrtFlg=startFlag s i,rxStpFlg=not$rxClrStp i},rxoNone s) -- invalid stop
  | otherwise = (s{rxFsm=RXIdle,rxStrtFlg=startFlag s i,rxStpFlg=stopFlag s i},RXO (Just$unpack$v2bv$rxBuf s) (rxStrtFlg s)$rxStpFlg s)

startFlag :: RX -> RXI -> Bool
startFlag s i = not (rxClrStrt i) && rxStrtFlg s

stopFlag :: RX -> RXI -> Bool
stopFlag s i = not (rxClrStp i)&&rxStpFlg s

rxoNone :: RX -> RXO
rxoNone s = RXO Nothing (rxStrtFlg s)$rxStpFlg s
