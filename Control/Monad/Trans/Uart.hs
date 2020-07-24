{-# LANGUAGE TupleSections #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
module Control.Monad.Trans.Uart
  ( -- * The Uart Monad
    Uart,
    runUart,
    -- * The UartT monad transformer
    UartT(UartT),
    runUartT,
    -- * functions
    read,
    write,
    -- * State
    U.UartTxRx,
    U.mkUartTxRx,
    -- * Types
    Byte,
    Tx,
    Rx
  ) where

import Clash.Prelude hiding (read)
import Control.Monad.Internal.Uart (Tx(Tx), Rx, Byte, UartTxRx)
import qualified Control.Monad.Internal.Uart as U (read, write, UartTxRx, mkUartTxRx)
import Control.Monad.RWS
import Control.Monad.Identity
--import qualified Control.Monad.Mealy as M
--import qualified Control.Monad.Trans as T
-- import qualified Control.Monad.Reader as R
-- import qualified Control.Monad.State as S
--import qualified Control.Monad.Identity as I
-- import qualified Control.Fsm as F

newtype UartT m a = UartT { unUartT :: RWST Rx Tx UartTxRx m a }
  deriving newtype ( Functor, Applicative, Monad
                   , MonadReader Rx
                   , MonadWriter Tx
                   , MonadState UartTxRx
                   , MonadRWS Rx Tx UartTxRx
                   , MonadFix
                   )
{-
instance Functor m => Functor (UartT m) where
  fmap f (UartT m) = UartT $ (fmap.fmap) f m

instance Monad m => Applicative (UartT m) where
  pure a = UartT $ pure (1, a)
  UartT mf <*> UartT ma = UartT $ do
    (txF, f) <- mf
    (txA, a) <- ma
    return (txF .&. txA, f a)

instance Monad m => Monad (UartT m) where
  return a = UartT $ return (1, a)
  UartT ma >>= mf = UartT $ do
    (txA, a) <- ma
    (txB, b) <- unUartT $ mf a
    return (txA .&. txB, b)
-}
type Uart a = UartT Identity a
{-
instance T.MonadTrans UartT where
  lift ma = UartT $ fmap (1,) $ M.lift ma
-}
runUartT :: Monad m => Rx -> UartTxRx -> UartT m a -> m (a, UartTxRx, Bit) 
runUartT r s m = (\(a, s', Tx w) -> (a, s', w)) <$> runRWST (unUartT m) r s 

runUart :: Rx -> UartTxRx -> Uart a -> (a, UartTxRx, Bit)
runUart r s = runIdentity . runUartT r s

read :: Monad m => UartT m (Maybe Byte)
read = UartT U.read

write :: Monad m => Byte -> UartT m Bool
write b = UartT $ U.write b
