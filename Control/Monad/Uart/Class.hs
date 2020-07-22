module Control.Monad.Uart.Class
  ( MonadUart(..)
  ) where

import Clash.Prelude hiding (read)
import Control.Monad.Mealy (MealyT)
import Control.Monad.Trans.Uart (UartT)
import Control.Monad.Internal.Uart (Byte, Rx, Tx)
import qualified Control.Monad.Trans.Uart as U (read, write)
import qualified Control.Monad.Trans as T (lift)

class Monad m => MonadUart m where
  read :: m (Maybe Byte)
  write :: Byte -> m Bool
  
instance Monad m => MonadUart (UartT m) where
  read = U.read
  write = U.write

instance MonadUart m => MonadUart (MealyT i s m) where
  read = T.lift read
  write b = T.lift (write b)
