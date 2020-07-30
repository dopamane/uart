{-# LANGUAGE DataKinds       #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE DeriveAnyClass  #-}
{-# LANGUAGE DeriveGeneric   #-}
module Control.Monad.Uart where

import Clash.Prelude
import Control.Monad.RWS
import Control.Lens hiding (Index, (:>))
import qualified Control.Fsm as F
import Vibe.Buffer
import Vibe.Counter

type Byte = BitVector 8
type Rx = Bit

newtype Tx = Tx { unTx :: Bit }

instance Semigroup Tx where
  Tx x <> Tx y = Tx $ x .&. y

instance Monoid Tx where
  mempty = Tx 1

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

--type UartT m a = RWST Rx Tx UartState m a
--type Uart a = UartT Identity a
