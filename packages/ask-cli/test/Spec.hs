module Main (main) where

import Ask.Cli (cliBanner)
import Ask.Cli.CommandSpec qualified as CommandSpec
import Ask.Cli.GeneratorSpec qualified as GeneratorSpec
import Ask.Cli.NamingSpec qualified as NamingSpec
import Ask.Cli.WiringSpec qualified as WiringSpec
import Test.Hspec (describe, hspec, it, shouldBe)

main :: IO ()
main = hspec $ do
  describe "Ask.Cli" $ do
    it "exposes the CLI banner" $ do
      cliBanner `shouldBe` "Ask CLI v0.1.0.0"
  NamingSpec.spec
  CommandSpec.spec
  GeneratorSpec.spec
  WiringSpec.spec
