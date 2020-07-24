module Control.Monad.Uart.Class
  ( MonadUart(..)
  ) where

import Clash.Prelude hiding (read)
import Control.Monad.Trans.Uart (UartT)
import Control.Monad.Internal.Uart (Byte)
import qualified Control.Monad.Trans.Uart as U (read, write)


class Monad m => MonadUart m where
  read :: m (Maybe Byte)
  write :: Byte -> m Bool
  
instance Monad m => MonadUart (UartT m) where
  read = U.read
  write = U.write
