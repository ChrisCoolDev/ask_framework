module Ask.Core.MonadSpec (spec) where

import Ask.Core.Monad
import Control.Exception (bracket_)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "Ask.Core.Monad" $ do
  it "runs computations with runAskM and reads env with asks" $ do
    res <- runAskM (10 :: Int) (asks (+ 5))
    res `shouldBe` 15

  it "scopes environment modifications with local" $ do
    res <- runAskM (10 :: Int) $ do
      inner <- local (* 2) ask
      outer <- ask
      pure (inner, outer)
    res `shouldBe` (20, 10)

  it "projects a sub-environment using withEnv" $ do
    let subAction :: AskM String Int
        subAction = asks length
    res <- runAskM ("hello", 42 :: Int) (withEnv fst subAction)
    res `shouldBe` 5

  it "supports MonadUnliftIO via withRunInIO" $ do
    ref <- newIORef ("" :: String)
    runAskM ("ok" :: String) $ do
      val <- ask
      withRunInIO $ \runInIO ->
        bracket_
          (modifyIORef' ref (++ "before-"))
          (modifyIORef' ref (++ "after"))
          (runInIO (liftIO (modifyIORef' ref (++ (val ++ "-")))))
    final <- readIORef ref
    final `shouldBe` "before-ok-after"
