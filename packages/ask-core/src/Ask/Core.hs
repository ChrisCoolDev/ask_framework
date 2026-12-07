module Ask.Core
  ( askVersion
  , module Ask.Core.Monad
  , module Ask.Core.DI
  , module Ask.Core.Container
  , module Ask.Core.Pagination
  , module Ask.Core.Error
  , module Ask.Core.Config
  , module Ask.Core.Logger
  ) where

import Ask.Core.Config
import Ask.Core.Container
import Ask.Core.DI
import Ask.Core.Error
import Ask.Core.Logger
import Ask.Core.Monad
import Ask.Core.Pagination

-- | Current version of the Ask framework.
askVersion :: String
askVersion = "0.1.0.0"
