module Ask.Core.ContainerSpec (spec) where

import Ask.Core.Container
import Ask.Core.DI (inject)
import Ask.Core.Monad (runAskM)
import Control.Exception (evaluate, try)
import Data.Text (Text)
import Test.Hspec (Spec, describe, it, shouldBe)

newtype RepoA = RepoA
  { getLabel :: Text
  }

newtype ServiceB = ServiceB
  { describeItem :: Text
  }

spec :: Spec
spec = describe "Ask.Core.Container" $ do
  it "registers and resolves multiple chained services via ContainerBuilder" $ do
    container <- buildContainer emptyContainer $ do
      singleton (RepoA {getLabel = "alpha"})
      provide $ do
        repo <- resolveIn @RepoA
        pure (ServiceB {describeItem = "svc:" <> repo.getLabel})

    res <- runAskM container $ do
      svc <- resolve @ServiceB
      mMissing <- tryResolve @Int
      pure (svc.describeItem, mMissing)
    res `shouldBe` ("svc:alpha", Nothing)

  it "integrates with Has dep Container for existing inject-based helpers" $ do
    container <- buildContainer emptyContainer (singleton (RepoA {getLabel = "via-has"}))
    res <- runAskM container $ do
      repo <- inject @RepoA
      pure repo.getLabel
    res `shouldBe` "via-has"

  it "throws MissingDependency when resolving an unregistered service" $ do
    let container = emptyContainer
    res <- try @ContainerError (runAskM container (resolve @ServiceB) >>= evaluate)
    case res of
      Left (MissingDependency depName) -> depName `shouldBe` "ServiceB"
      Left err -> fail ("expected MissingDependency, got: " <> show err)
      Right _ -> fail "expected MissingDependency"

  it "checks hasDep and validates multiple missing dependencies at once" $ do
    container <- buildContainer emptyContainer (singleton (RepoA {getLabel = "ok"}))
    hasDep @RepoA container `shouldBe` True
    hasDep @ServiceB container `shouldBe` False

    validateContainer [requireDep @RepoA] container `shouldBe` Right ()
    validateContainer [requireDep @RepoA, requireDep @ServiceB, requireDep @Int] container
      `shouldBe` Left ["ServiceB", "Int"]

    validateContainerIO [requireDep @RepoA] container

    singleErr <- try @ContainerError (validateContainerIO [requireDep @ServiceB] container)
    singleErr `shouldBe` Left (MissingDependency "ServiceB")

    multiErr <- try @ContainerError (validateContainerIO [requireDep @ServiceB, requireDep @Int] container)
    multiErr `shouldBe` Left (MissingDependencies ["ServiceB", "Int"])
