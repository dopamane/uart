{-# LANGUAGE BinaryLiterals #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE TypeApplications #-}

module Main (main) where

import Clash.Prelude
import qualified Data.List as L
import Data.Maybe
import Hardware.UART
import Test.Tasty
import Test.Tasty.HUnit

main :: IO ()
main = defaultMain $ testGroup "Hardware.UART"
  [ testGroup "TX"
    [testCase "idle" $ txT (TX 0 624 Nothing 0 False)
      (TXI Nothing False Nothing) @?=
      (TX 0 624 Nothing 0 False, TXO 1 False True)
    ,testCase "start" $ txT (TX 0 624 Nothing 0 False)
      (TXI (Just 0x01) False Nothing) @?=
      (TX 0 624 (Just 0b1000000010) 0 False, TXO 1 False True)
    ,testCase "step" $ txT (TX 0 624 (Just 0b1000000010) 0 False)
      (TXI Nothing False Nothing) @?=
      (TX 0 624 (Just 0b1000000010) 1 False, TXO 0 False False)
    ,testCase "next" $ txT (TX 0 624 (Just 0b1000000010) 624 False)
      (TXI Nothing False Nothing) @?=
      (TX 1 624 (Just 0b0100000001) 0 False, TXO 0 False False)
    ,testCase "final" $ txT (TX 9 624 (Just 0b0000000001) 624 False)
      (TXI Nothing False Nothing) @?=
      (TX 0 624 Nothing 0 False, TXO 1 False False)
    ,testCase "normaloverflow" $ txT (TX 4 624 (Just 0) 99 False)
      (TXI (Just 0xFF) False Nothing) @?=
      (TX 4 624 (Just 0) 100 True, TXO 0 False False)
    ,testCase"overflowoverflow" $ txT (TX 4 624 (Just 0) 100 True)
      (TXI Nothing False Nothing) @?=
      (TX 4 624 (Just 0) 101 True, TXO 0 True False)
    ,testCase"clearflag" $ txT (TX 2 624 (Just 1) 33 True)
      (TXI Nothing True Nothing) @?=
      (TX 2 624 (Just 1) 34 False, TXO 1 True False)
    ,testCase"setbaud" $ txT (TX 0 0 Nothing 0 False)
      (TXI Nothing False$Just 624) @?=
      (TX 0 624 Nothing 0 False,TXO 1 False True)
    ,testCase"setBaudRst" $ txT (TX 2 1248 (Just 0) 33 False)
      (TXI Nothing False$Just 624) @?=
      (TX 2 624 Nothing 33 False,TXO 0 False False)
    ]
  , testGroup "RX"
    [testCase "idleidle" $ rxT (RX RXIdle 0 624 0 (replicate d8 0) False False)
      (RXI 1 False False Nothing) @?=
      (RX RXIdle 0 624 0 (replicate d8 0) False False,RXO Nothing False False)
    ,testCase "idlestart" $ rxT (RX RXIdle 0 624 0 (replicate d8 0) False False)
      (RXI 0 False False Nothing) @?=
      (RX RXStart 0 624 1 (replicate d8 0) False False,RXO Nothing False False)
    ,testCase "startrecv" $ rxT (RX RXStart 0 624 312 (replicate d8 0) False False)
      (RXI 0 False False Nothing) @?=
      (RX RXRecv 0 624 0 (replicate d8 0) False False,RXO Nothing False False)
    ,testCase "startflag" $ rxT (RX RXStart 0 624 1 (replicate d8 0) False False)
      (RXI 1 False False Nothing) @?=
      (RX RXIdle 0 624 1 (replicate d8 0) True False,RXO Nothing False False)
    ,testCase "startclear" $ rxT (RX RXIdle 0 624 0 (replicate d8 0) True False)
      (RXI 1 True False Nothing) @?=
      (RX RXIdle 0 624 0 (replicate d8 0) False False, RXO Nothing True False)
    ,testCase "startfaultclear" $ rxT (RX RXStart 0 624 312 (replicate d8 0) False False)
      (RXI 1 True False Nothing) @?=
      (RX RXIdle 0 624 312 (replicate d8 0) False False, RXO Nothing False False)
    ,testCase "recvstep" $ rxT (RX RXRecv 0 624 0 (replicate d8 0) False False)
      (RXI 0 False False Nothing) @?=
      (RX RXRecv 0 624 1 (replicate d8 0) False False,RXO Nothing False False)
    ,testCase "recvrecv" $ rxT (RX RXRecv 0 624 624 (replicate d8 0) False False)
      (RXI 1 False False Nothing) @?=
      (RX RXRecv 1 624 0 (1:>replicate d7 0) False False,RXO Nothing False False)
    ,testCase "recvstop" $ rxT (RX RXRecv 7 624 624 (replicate d8 1) False False)
      (RXI 0 False False Nothing) @?=
      (RX RXStop 7 624 0 (0:>replicate d7 1) False False,RXO Nothing False False)
    ,testCase "stopstop" $ rxT (RX RXStop 7 624 0 (replicate d8 0) False False)
      (RXI 0 False False Nothing) @?=
      (RX RXStop 7 624 1 (replicate d8 0) False False,RXO Nothing False False)
    ,testCase "stopidle" $ rxT (RX RXStop 0 624 624 (1:>1:>1:>1:>replicate d4 0) False False)
      (RXI 1 False False Nothing) @?=
      (RX RXIdle 0 624 624 (1:>1:>1:>1:>replicate d4 0) False False,RXO (Just 0xF0) False False)
    ,testCase "stopflag" $ rxT (RX RXStop 0 624 624 (replicate d8 0) False False)
      (RXI 0 False False Nothing) @?=
      (RX RXIdle 0 624 624 (replicate d8 0) False True,RXO Nothing False False)
    ,testCase "stopfaultclear" $ rxT (RX RXStop 0 624 624 (replicate d8 0) False False)
      (RXI 0 False True Nothing) @?=
      (RX RXIdle 0 624 624 (replicate d8 0) False False,RXO Nothing False False)
    ,testCase "stopclear" $ rxT (RX RXIdle 0 624 624 (replicate d8 0) False True)
      (RXI 1 False True Nothing) @?=
      (RX RXIdle 0 624 624 (replicate d8 0) False False, RXO Nothing False True)
    ]
  , testCase "loopback" $
      mapMaybe rxWrd (simulateN @System (624*10) loopback (TXI (Just 0xAB) False Nothing:L.repeat (TXI Nothing False Nothing)))
      @?= [0xAB]
  ]

loopback :: HiddenClockResetEnable dom => Signal dom TXI -> Signal dom RXO
loopback = rxS 624 . fmap (rxIn . txDat) . txS 624
  where rxIn d = RXI d False False Nothing
