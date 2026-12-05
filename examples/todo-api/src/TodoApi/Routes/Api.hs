module TodoApi.Routes.Api (apiRoutes) where

import Ask
import TodoApi.Controllers.HealthController qualified as HealthController
import TodoApi.Controllers.TodoController qualified as TodoController
-- [ask:route-imports]

apiRoutes :: AppRoutes
apiRoutes = group "/api/v1" $ do
  get "/health" HealthController.index
  apiResource "/todos" TodoController.resource
  -- [ask:routes]
