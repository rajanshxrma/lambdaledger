module Main (main) where

import Test.Hspec

import qualified IntegrationSpec
import qualified PropSpec

main :: IO ()
main = hspec $ do
  PropSpec.spec
  IntegrationSpec.spec
