{-# LANGUAGE DeriveGeneric   #-}
{-# LANGUAGE DeriveAnyClass  #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE DataKinds       #-}
{-# LANGUAGE TupleSections   #-}
module Control.Monad.Internal.Uart where

import Clash.Prelude
import Control.Lens hiding (Index, (:>))
import Control.Monad.Mealy
import Control.Monad.Reader
import Data.Functor (($>))
import Vibe.Buffer
import Vibe.Counter (countUp)
import qualified Control.Fsm as F

type Byte = BitVector 8
type Rx = Bit
type Tx = Bit

data Status = Busy | Idle
  deriving (NFDataX, Generic)

data UartTx = UartTx
  { _txBuf :: SerializerR 10 Bit
  , _txClk :: Index 625 -- 19200 baud
  } deriving (Generic, NFDataX)
makeLenses ''UartTx

mkUartTx :: UartTx
mkUartTx = UartTx
  { _txBuf = mkSerializerR $ repeat 0
  , _txClk = 0
  }

data UartRx = UartRx
  { _rxBuf :: BufferL 8 Bit
  , _rxSmpl :: Index 625 -- 19200 baud
  } deriving (NFDataX, Generic)
makeLenses ''UartRx

mkUartRx :: UartRx
mkUartRx = UartRx
  { _rxBuf = mkBufferL $ repeat 0
  , _rxSmpl = 0
  } 

uartRx :: MealyT Rx (F.Fsm 4 UartRx) m (Maybe Byte)
uartRx = do
  (rxStatus, rxByte) <- F.fsm $ rxIdle :> rxStart :> rxRecv :> rxStop :> Nil
  return $ guard (F.isDone rxStatus) $> rxByte
  where
    rxIdle = do
      rxLow <- asks (== low)
      when rxLow $ rxSmpl .= 1
      return . (,0) $ if rxLow
        then F.Done
        else F.Busy
    rxStart = do
      rxLow <- asks (== low)
      done <- zoom rxSmpl $ countUp 312
      return . (,0) $ if done
        then if rxLow
          then F.Done
          else F.Goto 0
        else F.Busy
    rxRecv = do
      smplDone <- zoom rxSmpl $ countUp maxBound
      if smplDone
        then do
          i <- ask
          maybe (F.Busy, 0) (const (F.Done, 0)) <$> zoom rxBuf (bufferL i)
        else return (F.Busy, 0)
    rxStop = do
      smplDone <- zoom rxSmpl $ countUp maxBound
      b <- uses rxBuf (v2bv . getBufferL)
      return . (,b) $ if smplDone
        then F.Done
        else F.Busy
{-  
data UartTxRx = UartTxRx
  { _tx :: F.Fsm 2 UartTx
  , _rx :: F.Fsm 4 UartRx
  } deriving (Generic, NFDataX)
makeLenses ''UartTxRx

mkUartTxRx :: UartTxRx
mkUartTxRx = UartTxRx
  { _tx = F.mkFsm mkUartTx
  , _rx = F.mkFsm mkUartRx
  }

data UartState = UartState
  { _txrx :: UartTxRx
  , _hexFsm :: F.Fsm 2 Byte
  } deriving (NFDataX, Generic)
makeLenses ''UartState

mkUartState :: UartState
mkUartState = UartState
  { _txrx = mkUartTxRx
  , _hexFsm = F.mkFsm 0
  }

data UartPeripheral = UartPeripheral
  { _uartInstrM :: Maybe Instr
  , _recv       :: Byte
  , _uartState  :: UartState
  } deriving (NFDataX, Generic)
makeLenses ''UartPeripheral

mkUartPeripheral :: UartPeripheral
mkUartPeripheral = UartPeripheral
  { _uartInstrM = Nothing
  , _recv = 0
  , _uartState = mkUartState
  }
-}
