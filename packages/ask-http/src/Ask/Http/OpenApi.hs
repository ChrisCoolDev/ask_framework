module Ask.Http.OpenApi
  ( OpenApiInfo (..)
  , generateOpenApiSpec
  , openApiJsonHandler
  , swaggerUiHandler
  ) where

import Ask.Http.Middleware (Handler)
import Ask.Http.Request (HttpMethod, methodToText, splitPathSegments)
import Ask.Http.Response (ok, textResponse, withContentType)
import Ask.Http.Router (RouteInfo (..), Router, listRoutes)
import Data.Aeson (Value (..), object, (.=))
import Data.Aeson.Key qualified as Key
import Data.Char (isAlphaNum)
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T

-- | Top-level metadata for generated OpenAPI 3.1 documents.
data OpenApiInfo = OpenApiInfo
  { title :: !Text
  , version :: !Text
  , description :: !(Maybe Text)
  }
  deriving stock (Eq, Show)

toOpenApiSegment :: Text -> (Text, Maybe Text)
toOpenApiSegment seg = case T.uncons seg of
  Just (':', pName) -> ("{" <> pName <> "}", Just pName)
  Just ('*', wName) -> ("{" <> wName <> "}", Just wName)
  _ -> (seg, Nothing)

toOpenApiPath :: Text -> (Text, [Text])
toOpenApiPath rawPath =
  let segs = splitPathSegments rawPath
      converted = map toOpenApiSegment segs
      oaPath = "/" <> T.intercalate "/" (map fst converted)
      paramNames = mapMaybe snd converted
   in (oaPath, paramNames)

deriveTag :: Text -> Text
deriveTag rawPath =
  let segs = splitPathSegments rawPath
      stripped = case segs of
        ("api" : v : rest) | "v" `T.isPrefixOf` v -> rest
        ("api" : rest) -> rest
        _ -> segs
      nonParams = filter (\s -> not (":" `T.isPrefixOf` s || "*" `T.isPrefixOf` s)) stripped
   in case nonParams of
        (t : _) -> t
        [] -> "default"

buildOperationId :: HttpMethod -> Text -> Text
buildOperationId m oaPath =
  let verb = T.toLower (methodToText m)
      slug =
        T.intercalate
          "_"
          ( filter (not . T.null)
              . map (T.filter isAlphaNum)
              $ splitPathSegments oaPath
          )
   in if T.null slug then verb <> "_root" else verb <> "_" <> slug

buildPathParam :: Text -> Value
buildPathParam pName =
  object
    [ "name" .= pName
    , "in" .= ("path" :: Text)
    , "required" .= True
    , "schema" .= object ["type" .= ("string" :: Text)]
    ]

defaultResponses :: Value
defaultResponses =
  object
    [ "200" .= object ["description" .= ("Success" :: Text)]
    , "400" .= object ["description" .= ("Bad Request" :: Text)]
    , "422" .= object ["description" .= ("Validation Failed" :: Text)]
    , "500" .= object ["description" .= ("Internal Server Error" :: Text)]
    ]

buildOperation :: RouteInfo -> [Text] -> Text -> Value
buildOperation rInfo paramNames oaPath =
  let baseFields =
        [ "operationId" .= buildOperationId rInfo.method oaPath
        , "tags" .= [deriveTag rInfo.path]
        , "responses" .= defaultResponses
        ]
      paramFields =
        if null paramNames
          then []
          else ["parameters" .= map buildPathParam paramNames]
   in object (baseFields <> paramFields)

-- | Introspect all registered routes in a 'Router' into an OpenAPI 3.1.0 JSON 'Value'.
generateOpenApiSpec :: OpenApiInfo -> Router env -> Value
generateOpenApiSpec info router =
  let routes = listRoutes router
      insertRoute acc rInfo =
        let (oaPath, paramNames) = toOpenApiPath rInfo.path
            methodKey = T.toLower (methodToText rInfo.method)
            opVal = buildOperation rInfo paramNames oaPath
         in Map.insertWith Map.union oaPath (Map.singleton methodKey opVal) acc
      pathsMap = foldl' insertRoute Map.empty routes
      pathsJson =
        object
          [ Key.fromText oaPath .= object [Key.fromText m .= op | (m, op) <- Map.toList ops]
          | (oaPath, ops) <- Map.toList pathsMap
          ]
      infoFields =
        [ "title" .= info.title
        , "version" .= info.version
        ]
          <> maybe [] (\d -> ["description" .= d]) info.description
   in object
        [ "openapi" .= ("3.1.0" :: Text)
        , "info" .= object infoFields
        , "paths" .= pathsJson
        ]

-- | Handler serving the generated OpenAPI 3.1.0 specification as JSON.
openApiJsonHandler :: OpenApiInfo -> Router env -> Handler env
openApiJsonHandler info router _ = ok (generateOpenApiSpec info router)

-- | Handler serving an interactive Swagger UI HTML page pointing to @specUrl@.
swaggerUiHandler :: Text -> Handler env
swaggerUiHandler specUrl _ =
  let html =
        T.unlines
          [ "<!DOCTYPE html>"
          , "<html lang=\"en\">"
          , "<head>"
          , "  <meta charset=\"utf-8\" />"
          , "  <title>Ask API Documentation</title>"
          , "  <link rel=\"stylesheet\" href=\"https://unpkg.com/swagger-ui-dist@5/swagger-ui.css\" />"
          , "</head>"
          , "<body>"
          , "  <div id=\"swagger-ui\"></div>"
          , "  <script src=\"https://unpkg.com/swagger-ui-dist@5/swagger-ui-bundle.js\"></script>"
          , "  <script>"
          , "    window.onload = function() {"
          , "      SwaggerUIBundle({ url: \"" <> T.replace "\"" "\\\"" specUrl <> "\", dom_id: '#swagger-ui' });"
          , "    };"
          , "  </script>"
          , "</body>"
          , "</html>"
          ]
      res = withContentType "text/html; charset=utf-8" (textResponse 200 html)
   in pure res
