module TodoApi.Controllers.HealthController
  ( index
  ) where

import Ask (AppHandler, askVersion, ok)
import Ask.Db.Sqlite (sqliteDriverName)
import Data.Aeson (object, (.=))
import Data.Text (Text)

index :: AppHandler
index _ =
  ok
    ( object
        [ "status" .= ("ok" :: Text)
        , "framework" .= ("Ask" :: Text)
        , "version" .= askVersion
        , "driver" .= sqliteDriverName
        ]
    )
