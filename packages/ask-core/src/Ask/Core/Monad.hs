module Ask.Core.Monad
  ( AskM (..)
  , runAskM
  , withEnv
  , ask
  , asks
  , local
  , liftIO
  , MonadUnliftIO (..)
  ) where

import Control.Monad.IO.Class (MonadIO (liftIO))
import Control.Monad.IO.Unlift (MonadUnliftIO (withRunInIO))
import Control.Monad.Reader (MonadReader (ask, local), asks)
import Control.Monad.Trans.Reader (ReaderT (..), runReaderT, withReaderT)

-- | Core application monad for Ask: @ReaderT env IO@.
newtype AskM env a = AskM
  { unAskM :: ReaderT env IO a
  }
  deriving newtype
    ( Functor
    , Applicative
    , Monad
    , MonadIO
    , MonadReader env
    )

instance MonadUnliftIO (AskM env) where
  withRunInIO inner =
    AskM $
      ReaderT $ \env ->
        inner (\action -> runAskM env action)

-- | Execute an 'AskM' computation with the given environment.
runAskM :: env -> AskM env a -> IO a
runAskM env action = runReaderT action.unAskM env

-- | Run an 'AskM' computation using a projected sub-environment.
withEnv :: (env' -> env) -> AskM env a -> AskM env' a
withEnv f action = AskM (withReaderT f action.unAskM)
