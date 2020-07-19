module Control.Monad.Uart.Class
  ( MonadUart(..)
  ) where

import Clash.Prelude

type Byte = BitVector 8
type Rx = Bit
type Tx = Bit

data Status = Busy | Idle
  deriving (NFDataX, Generic)

class Monad m => MonadUart m where
  read :: m Byte
  status :: m Status
  write :: Byte -> m ()
  
