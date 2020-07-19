module Control.Monad.Trans.Uart
  ( -- * The Uart Monad
    Uart,
    runUart,
    -- * The UartT monad transformer
    UartT(..)
  ) where

type Uart o = UartT Identity o

runUart :: Uart o -> 
