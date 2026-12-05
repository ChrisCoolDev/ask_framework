module Ask.Core.DISpec (spec) where

import Ask.Core.DI (Has (..), inject, injectWith)
import Ask.Core.Monad (liftIO, runAskM)
import Data.Text (Text)
import Test.Hspec (Spec, describe, it, shouldBe)

newtype GreeterService = GreeterService
  { greet :: Text -> IO Text
  }

newtype ClockService = ClockService
  { nowIso :: IO Text
  }

data AppEnv = AppEnv
  { greeter :: GreeterService
  , clock :: ClockService
  }

instance Has GreeterService AppEnv where
  getDep env = env.greeter

instance Has ClockService AppEnv where
  getDep env = env.clock

spec :: Spec
spec = describe "Ask.Core.DI" $ do
  it "injects multiple handles from AppEnv and allows swapping mocks" $ do
    let prodEnv =
          AppEnv
            { greeter = GreeterService {greet = \name -> pure ("Hello, " <> name)}
            , clock = ClockService {nowIso = pure "2026-12-05T00:00:00Z"}
            }
        testEnv =
          prodEnv
            { greeter = GreeterService {greet = \name -> pure ("Mocked: " <> name)}
            }
        handler = do
          g <- inject @GreeterService
          ts <- injectWith @ClockService (.nowIso) >>= liftIO
          msg <- liftIO (g.greet "Ask")
          pure (msg <> " @ " <> ts)
    prodRes <- runAskM prodEnv handler
    testRes <- runAskM testEnv handler
    prodRes `shouldBe` "Hello, Ask @ 2026-12-05T00:00:00Z"
    testRes `shouldBe` "Mocked: Ask @ 2026-12-05T00:00:00Z"

  it "supports direct Has a a injection via the overlappable instance" $ do
    let action = inject @Text
    res <- runAskM ("direct" :: Text) action
    res `shouldBe` "direct"
