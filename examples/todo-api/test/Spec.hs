module Main (main) where

import Test.Hspec (hspec)
import TodoApi.IntegrationSpec qualified as IntegrationSpec
import TodoApi.ServiceSpec qualified as ServiceSpec

main :: IO ()
main = hspec $ do
  ServiceSpec.spec
  IntegrationSpec.spec
