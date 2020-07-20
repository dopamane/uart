module Control.Monad.Uart.Class
  ( MonadUart(..)
  ) where

import Clash.Prelude
import Control.Monad.Trans.Uart (UartT)
import qualified Control.Monad.Trans.Uart as U (read, status, write, Byte, Rx, Tx, Status)

class Monad m => MonadUart m where
  read :: m Byte
  status :: m Status
  write :: Byte -> m ()
  
instance Monad m => MonadUart (UartT m) where
  read = U.read
  status = U.status
  write = U.write

instance MonadUart m => MonadUart (MealyT i s m) where
  read = T.lift read
  status = T.lift status
  write = T.lift write
