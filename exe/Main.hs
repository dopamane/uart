module Main (main) where

import Data.Version
import Options.Applicative
import Paths_uart

main :: IO ()
main = do
  cli <- customExecParser (prefs$showHelpOnError<>showHelpOnEmpty) $
    info (parser <**> simpleVersioner (showVersion version) <**> helper) $
    progDesc "UART hardware"
  case cli of
    Compile -> undefined
    Echo -> undefined


data CLI=Compile|Echo

parser :: Parser CLI
parser =hsubparser$mconcat
  [ command "compile" $ info (pure Compile) $ progDesc "Compile module"
  , command "echo" $ info (pure Echo) $ progDesc "Echo demo"]
