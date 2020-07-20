module Control.Monad.Uart.Class
  ( MonadUart(..)
  ) where

import Clash.Prelude
import Control.Monad.Trans.Uart (UartT)
import qualified Control.Monad.Trans.Uart as U (read, status, write)

type Byte = BitVector 8
type Rx = Bit
type Tx = Bit

data Status = Busy | Idle
  deriving (NFDataX, Generic)

class Monad m => MonadUart m where
  read :: m Byte
  status :: m Status
  write :: Byte -> m ()
  
instance Monad m => MonadUart (UartT m) where
  read = U.read
  status = U.status
  write = U.write
