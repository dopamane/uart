module Control.Monad.Trans.Uart
  ( -- * The Uart Monad
    Uart,
    runUart,
    -- * The UartT monad transformer
    UartT(..)
  ) where

type Rx = Bit
type Tx = Bit

data UartS = UartS
  { 

newtype UartT m o = UartT { runUartT :: MealyT Rx UartS m (Tx, o) }

type Uart o = UartT Identity o

runUart :: Uart o -> 

instance MonadTras UartT where
  lift = undefined
