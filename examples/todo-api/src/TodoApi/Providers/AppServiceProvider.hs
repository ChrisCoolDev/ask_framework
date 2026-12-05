module TodoApi.Providers.AppServiceProvider (appProviders) where

import Ask (ContainerBuilder)
import TodoApi.Services.TodoService (registerTodoService)
-- [ask:provider-imports]

appProviders :: ContainerBuilder ()
appProviders = do
  registerTodoService
  -- [ask:providers]
  pure ()
