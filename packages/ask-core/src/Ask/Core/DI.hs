module Ask.Core.DI
  ( Has (..)
  , inject
  , injectWith
  ) where

import Ask.Core.Monad (AskM, asks)

-- | Capability constraint indicating that @env@ provides a dependency of type @dep@.
class Has dep env where
  getDep :: env -> dep

instance {-# OVERLAPPABLE #-} Has a a where
  getDep = id

-- | Retrieve a dependency @dep@ from the current 'AskM' environment.
inject :: forall dep env. Has dep env => AskM env dep
inject = asks (getDep @dep)

-- | Retrieve a dependency @dep@ and project a value from it.
injectWith :: forall dep env a. Has dep env => (dep -> a) -> AskM env a
injectWith f = f <$> inject @dep
