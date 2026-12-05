module TodoApi.Controllers.HealthController
  ( index
  ) where

import Ask (Handler, askVersion, ok)
import Ask.Db.Sqlite (sqliteDriverName)
import Data.Aeson (object, (.=))
import Data.Text (Text)

index :: Handler env
index _ =
  ok
    ( object
        [ "status" .= ("ok" :: Text)
        , "framework" .= ("Ask" :: Text)
        , "version" .= askVersion
        , "driver" .= sqliteDriverName
        ]
    )
