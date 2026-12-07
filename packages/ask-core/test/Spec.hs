module Main (main) where

import Ask.Core (askVersion)
import Ask.Core.ConfigSpec qualified as ConfigSpec
import Ask.Core.ContainerSpec qualified as ContainerSpec
import Ask.Core.DISpec qualified as DISpec
import Ask.Core.ErrorSpec qualified as ErrorSpec
import Ask.Core.LoggerSpec qualified as LoggerSpec
import Ask.Core.MonadSpec qualified as MonadSpec
import Ask.Core.PaginationSpec qualified as PaginationSpec
import Test.Hspec (describe, hspec, it, shouldBe)

main :: IO ()
main = hspec $ do
  describe "Ask.Core" $ do
    it "exposes the framework version" $ do
      askVersion `shouldBe` "0.1.0.0"
  MonadSpec.spec
  DISpec.spec
  ContainerSpec.spec
  PaginationSpec.spec
  ErrorSpec.spec
  ConfigSpec.spec
  LoggerSpec.spec
