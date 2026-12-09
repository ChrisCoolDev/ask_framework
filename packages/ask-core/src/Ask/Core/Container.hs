{-# LANGUAGE AllowAmbiguousTypes #-}

module Ask.Core.Container
  ( Container
  , ContainerError (..)
  , emptyContainer
  , registerValue
  , lookupDep
  , hasDep
  , resolveDepIO
  , DependencyCheck (..)
  , requireDep
  , validateContainer
  , validateContainerIO
  , App
  , resolve
  , tryResolve
  , ContainerBuilder (..)
  , singleton
  , resolveIn
  , tryResolveIn
  , provide
  , buildContainer
  ) where

import Ask.Core.DI (Has (..))
import Ask.Core.Monad (AskM, ask, asks)
import Control.Exception (Exception (..), throw, throwIO)
import Control.Monad.IO.Class (MonadIO (..))
import Data.Dynamic (Dynamic, fromDynamic, toDyn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import Data.Text qualified as T
import Data.Typeable (TypeRep, Typeable, typeRep)

-- | Runtime type-indexed service container inspired by Laravel's IoC container.
newtype Container = Container (Map TypeRep Dynamic)

-- | Exception thrown when requested service(s) are missing from the 'Container'.
data ContainerError
  = MissingDependency !Text
  | MissingDependencies ![Text]
  deriving stock (Eq, Show)

instance Exception ContainerError where
  displayException (MissingDependency depName) =
    "Missing dependency in Ask Container: "
      <> T.unpack depName
      <> ". Make sure it is registered in AppServiceProvider (or a ServiceProvider)."
  displayException (MissingDependencies depNames) =
    "Missing dependencies in Ask Container: "
      <> T.unpack (T.intercalate ", " depNames)
      <> ". Make sure they are registered in AppServiceProvider (or a ServiceProvider)."

-- | An empty 'Container'.
emptyContainer :: Container
emptyContainer = Container Map.empty

-- | Register (or replace) a value in the 'Container' keyed by its 'TypeRep'.
registerValue :: forall a. Typeable a => a -> Container -> Container
registerValue val (Container m) =
  Container (Map.insert (typeRep (Proxy @a)) (toDyn val) m)

-- | Look up a dependency in the 'Container' by type.
lookupDep :: forall a. Typeable a => Container -> Maybe a
lookupDep (Container m) = do
  dyn <- Map.lookup (typeRep (Proxy @a)) m
  fromDynamic dyn

-- | Check whether a dependency of type @a@ is registered in the 'Container'.
hasDep :: forall a. Typeable a => Container -> Bool
hasDep (Container m) = Map.member (typeRep (Proxy @a)) m

-- | Resolve a dependency in 'IO', throwing 'ContainerError' if it is not registered.
resolveDepIO :: forall a. Typeable a => Container -> IO a
resolveDepIO c = case lookupDep @a c of
  Just val -> pure val
  Nothing -> throwIO (MissingDependency (T.pack (show (typeRep (Proxy @a)))))

-- | Declarative requirement check evaluated against a booted 'Container'.
newtype DependencyCheck = DependencyCheck
  { checkDep :: Container -> Maybe Text
  }

-- | Require a dependency of type @a@ to exist in the 'Container' at boot time.
requireDep :: forall a. Typeable a => DependencyCheck
requireDep =
  DependencyCheck $ \c ->
    if hasDep @a c
      then Nothing
      else Just (T.pack (show (typeRep (Proxy @a))))

-- | Validate a list of 'DependencyCheck's against a 'Container', collecting all missing types.
validateContainer :: [DependencyCheck] -> Container -> Either [Text] ()
validateContainer checks c =
  case mapMaybe (\chk -> chk.checkDep c) checks of
    [] -> Right ()
    missing -> Left missing

-- | Validate a 'Container' in 'IO', throwing 'MissingDependency' or 'MissingDependencies' on failure.
validateContainerIO :: [DependencyCheck] -> Container -> IO ()
validateContainerIO checks c = case validateContainer checks c of
  Right () -> pure ()
  Left [single] -> throwIO (MissingDependency single)
  Left many -> throwIO (MissingDependencies many)

instance {-# OVERLAPPING #-} Has Container Container where
  getDep = id

instance {-# OVERLAPPABLE #-} Typeable dep => Has dep Container where
  getDep c =
    fromMaybe
      (throw (MissingDependency (T.pack (show (typeRep (Proxy @dep))))))
      (lookupDep @dep c)

-- | Convenience alias for Ask computations running against the Laravel-style 'Container'.
type App = AskM Container

-- | Resolve a registered dependency inside 'App' (throws 'ContainerError' if missing).
resolve :: forall dep. Typeable dep => App dep
resolve = ask >>= liftIO . resolveDepIO @dep

-- | Optionally resolve a registered dependency inside 'App'.
tryResolve :: forall dep. Typeable dep => App (Maybe dep)
tryResolve = asks (lookupDep @dep)

-- | Builder monad used by service providers to register and wire services.
newtype ContainerBuilder a = ContainerBuilder
  { runContainerBuilder :: Container -> IO (a, Container)
  }

instance Functor ContainerBuilder where
  fmap f (ContainerBuilder g) = ContainerBuilder $ \c -> do
    (a, c') <- g c
    pure (f a, c')

instance Applicative ContainerBuilder where
  pure a = ContainerBuilder $ \c -> pure (a, c)
  ContainerBuilder ff <*> ContainerBuilder fa = ContainerBuilder $ \c -> do
    (f, c1) <- ff c
    (a, c2) <- fa c1
    pure (f a, c2)

instance Monad ContainerBuilder where
  ContainerBuilder fa >>= k = ContainerBuilder $ \c -> do
    (a, c1) <- fa c
    (k a).runContainerBuilder c1

instance MonadIO ContainerBuilder where
  liftIO io = ContainerBuilder $ \c -> do
    a <- io
    pure (a, c)

-- | Register a concrete singleton instance in the container being built.
singleton :: Typeable a => a -> ContainerBuilder ()
singleton val = ContainerBuilder $ \c -> pure ((), registerValue val c)

-- | Resolve a previously registered dependency during container construction.
resolveIn :: forall a. Typeable a => ContainerBuilder a
resolveIn = ContainerBuilder $ \c -> do
  val <- resolveDepIO @a c
  pure (val, c)

-- | Try to resolve an optional dependency during container construction.
tryResolveIn :: forall a. Typeable a => ContainerBuilder (Maybe a)
tryResolveIn = ContainerBuilder $ \c -> pure (lookupDep @a c, c)

-- | Construct a dependency inside 'ContainerBuilder' and immediately register it.
provide :: Typeable a => ContainerBuilder a -> ContainerBuilder ()
provide builder = builder >>= singleton

-- | Execute a 'ContainerBuilder' starting from a seed 'Container'.
buildContainer :: Container -> ContainerBuilder () -> IO Container
buildContainer seed builder = snd <$> builder.runContainerBuilder seed
