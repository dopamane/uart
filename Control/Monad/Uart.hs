{-# LANGUAGE DeriveGeneric   #-}
{-# LANGUAGE DeriveAnyClass  #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE DataKinds       #-}
{-# LANGUAGE TupleSections   #-}
{-# LANGUAGE LambdaCase      #-}
module Control.Monad.Uart
  ( Byte
  , Rx
  , Tx(Tx)
  , unTx
  , UartTxRx
  , mkUartTxRx
  , tx
  , rx
  , read
  , write
  , Uart
  , runUart
  ) where

import Clash.Prelude hiding (read)
import Control.Lens hiding (Index, (:>))
import Control.Monad.RWS
import Vibe.Buffer
import Vibe.Counter (countUp)
import qualified Control.Fsm as F

type Byte = BitVector 8
type Rx = Bit
newtype Tx = Tx { unTx :: Bit }

instance Semigroup Tx where
  Tx x <> Tx y = Tx $ x .&. y

instance Monoid Tx where
  mempty = Tx 1

data Status = Busy | Idle
  deriving (NFDataX, Generic)

-- Transmitter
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

uartTx :: Monad m => Byte -> RWST i Tx (F.Fsm 2 UartTx) m (F.Status 2)
uartTx txData = F.fsm_ $ txStart :> txSend :> Nil
  where
    txStart = do
      txBuf .= setSerializerR (bv2v (mkTxBuf txData))
      txClk .= 0
      return F.Done
    txSend = do
      txOut <- uses txBuf getR
      tell $ Tx txOut
      clkDone <- zoom txClk $ countUp maxBound
      if clkDone
        then do
          (done, _) <- zoom txBuf serializeR
          return $ if done
            then F.Done
            else F.Busy
        else return F.Busy

mkTxBuf :: Byte -> BitVector 10
mkTxBuf b = (1 :: BitVector 1) ++# b ++# (0 :: BitVector 1) 

-- Receiver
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

uartRx :: (Monad m, Monoid w) => RWST Rx w (F.Fsm 4 UartRx) m (F.Status 4, Byte)
uartRx = F.fsm $ rxIdle :> rxStart :> rxRecv :> rxStop :> Nil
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

read :: (Monad m, Monoid w) => RWST Rx w UartTxRx m (Maybe Byte)
read = do
  (rxStatus, rxByte) <- zoom rx uartRx
  return $ case rxStatus of
    F.Done -> Just rxByte
    _ -> Nothing

write :: Monad m => Byte -> RWST r Tx UartTxRx m Bool
write = fmap F.isDone . zoom tx . uartTx

type Uart m a = RWST Rx Tx UartTxRx m a

runUart :: Rx -> UartTxRx -> Uart m a -> m (a, UartTxRx, Tx)
runUart i s m = runRWST m i s

{-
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
