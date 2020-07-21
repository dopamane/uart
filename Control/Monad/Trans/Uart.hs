module Control.Monad.Trans.Uart
  ( -- * The Uart Monad
    Uart,
    runUart,
    -- * The UartT monad transformer
    UartT(..)
  ) where

import Control.Monad.Mealy
import Control.Monad.Internal.Uart

data Status = Busy | Idle
  deriving (NFDataX, Generic)

data UartS = UartS
  { 
  } deriving (NFDataX, Generic)

mkUartS :: UartS
mkUartS = undefined

newtype UartT m o = UartT { unUartT :: MealyT Rx UartS m (Tx, o) }
  deriving newtype ( Functor, Applicative, Monad
                   , MonadReader Rx
                   , MonadState UartS
                   , MonadFix
                   )

type Uart o = UartT Identity o

runUartT :: UartS -> Rx -> UartT m o -> m (UartS, (Tx, o))
runUartT s i m = runMealyT (unUartT m) s i

runUart :: UartS -> Rx -> Uart o -> (UartS, (Tx, o))
runUart s i = runIdentity . runUartT s i 

instance MonadTrans UartT where
  lift = UartT . lift . lift
