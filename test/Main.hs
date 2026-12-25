{-# LANGUAGE BinaryLiterals #-}

module Main (main) where

import Hardware.UART
import Test.Tasty
import Test.Tasty.HUnit

main :: IO ()
main = defaultMain $ testGroup "Hardware.UART"
  [testCase "idle" $ txT (TX 0 624 Nothing 0) Nothing @?= (TX 0 624 Nothing 0, TXO 1)
  ,testCase "start" $ txT (TX 0 624 Nothing 0) (Just $ TXSend 0x01) @?=
    (TX 0 624 (Just 0b1000000010) 0, TXO 1)
  ,testCase "step" $ txT (TX 0 624 (Just 0b1000000010) 0) Nothing @?=
    (TX 0 624 (Just 0b1000000010) 1, TXO 0)
  ,testCase "next" $ txT (TX 0 624 (Just 0b1000000010) 624) Nothing @?=
    (TX 1 624 (Just 0b0100000001) 0, TXO 0)
  ,testCase "final" $ txT (TX 9 624 (Just 0b0000000001) 624) Nothing @?=
    (TX 0 624 Nothing 0, TXO 1)
  ]
