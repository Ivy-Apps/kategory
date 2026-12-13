-- | The protocol suite: the protocol feature's unit specs alone.
module Main (main) where

import ProtocolSpecs qualified
import Test.Hspec (hspec)
import TestHook (unitHook)

main :: IO ()
main = hspec (unitHook ProtocolSpecs.spec)
