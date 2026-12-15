module Main (main) where

import Integration qualified
import Test.Hspec (describe, hspec)
import Unit qualified

main :: IO ()
main = hspec $ do
  describe "Unit" Unit.spec
  describe "Integration" Integration.spec
