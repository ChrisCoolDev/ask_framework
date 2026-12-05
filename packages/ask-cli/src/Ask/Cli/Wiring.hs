module Ask.Cli.Wiring
  ( ProjectInfo (..)
  , detectProjectInfo
  , discoverSourceModules
  , syncCabalExposedModules
  , wireResourceIntoProject
  ) where

import Ask.Cli.Naming (toKebabCase, toPascalCase)
import Control.Monad (forM)
import Data.Char (isSpace)
import Data.List (find, sort)
import Data.Maybe (catMaybes)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import System.Directory (doesDirectoryExist, doesFileExist, listDirectory)
import System.FilePath (dropExtension, takeExtension, (</>))

data ProjectInfo = ProjectInfo
  { cabalFile :: !FilePath
  , packageName :: !Text
  , namespace :: !Text
  }
  deriving stock (Eq, Show)

findCabalFile :: FilePath -> IO (Maybe FilePath)
findCabalFile targetDir = do
  exists <- doesDirectoryExist targetDir
  if not exists
    then pure Nothing
    else do
      entries <- sort <$> listDirectory targetDir
      let cabals = filter (\f -> takeExtension f == ".cabal") entries
      case cabals of
        [] -> pure Nothing
        (f : _) -> pure (Just (targetDir </> f))

extractCabalPackageName :: Text -> Maybe Text
extractCabalPackageName raw =
  let ls = T.lines raw
      matchName l =
        let stripped = T.stripStart l
         in T.stripPrefix "name:" stripped
   in case catMaybes (map matchName ls) of
        (v : _) ->
          let trimmed = T.strip v
           in if T.null trimmed then Nothing else Just trimmed
        [] -> Nothing

detectNamespace :: FilePath -> Text -> IO Text
detectNamespace targetDir pkgName = do
  let srcDir = targetDir </> "src"
  srcExists <- doesDirectoryExist srcDir
  if not srcExists
    then pure (toPascalCase pkgName)
    else do
      entries <- sort <$> listDirectory srcDir
      dirs <-
        fmap catMaybes $
          forM entries $ \e -> do
            isDir <- doesDirectoryExist (srcDir </> e)
            pure (if isDir then Just e else Nothing)
      appDir <-
        fmap (find (const True) . catMaybes) $
          forM dirs $ \d -> do
            hasApp <- doesFileExist (srcDir </> d </> "App.hs")
            pure (if hasApp then Just d else Nothing)
      pure $ case appDir of
        Just d -> T.pack d
        Nothing -> case dirs of
          (d : _) -> T.pack d
          [] -> toPascalCase pkgName

-- | Inspect @targetDir@ for a @.cabal@ file and primary Haskell namespace.
detectProjectInfo :: FilePath -> IO (Maybe ProjectInfo)
detectProjectInfo targetDir = do
  mCabal <- findCabalFile targetDir
  case mCabal of
    Nothing -> pure Nothing
    Just cabalPath -> do
      content <- TIO.readFile cabalPath
      let pkgName = case extractCabalPackageName content of
            Just n -> n
            Nothing -> T.pack (dropExtension cabalPath)
      ns <- detectNamespace targetDir pkgName
      pure
        ( Just
            ProjectInfo
              { cabalFile = cabalPath
              , packageName = pkgName
              , namespace = ns
              }
        )

-- | Recursively discover all @.hs@ modules under @src/@ as dotted module names.
discoverSourceModules :: FilePath -> IO [Text]
discoverSourceModules targetDir = do
  let srcDir = targetDir </> "src"
  exists <- doesDirectoryExist srcDir
  if not exists
    then pure []
    else sort <$> walk [] srcDir
  where
    walk :: [Text] -> FilePath -> IO [Text]
    walk prefixSegs dir = do
      entries <- sort <$> listDirectory dir
      fmap concat $
        forM entries $ \entry -> do
          let fullPath = dir </> entry
          isDir <- doesDirectoryExist fullPath
          if isDir
            then walk (prefixSegs <> [T.pack entry]) fullPath
            else
              if takeExtension entry == ".hs"
                then
                  let modSeg = T.pack (dropExtension entry)
                   in pure [T.intercalate "." (prefixSegs <> [modSeg])]
                else pure []

leadingSpaces :: Text -> Int
leadingSpaces = T.length . T.takeWhile (== ' ')

isLibraryHeader :: Text -> Bool
isLibraryHeader line =
  let t = T.strip line
   in leadingSpaces line == 0 && (t == "library" || "library " `T.isPrefixOf` t)

isTopLevelStanza :: Text -> Bool
isTopLevelStanza line =
  let stripped = T.strip line
   in not (T.null stripped)
        && not ("--" `T.isPrefixOf` stripped)
        && leadingSpaces line == 0

rewriteExposedModules :: [Text] -> Text -> Text
rewriteExposedModules modules cabalText =
  let ls = T.lines cabalText
      updated = goOutside ls
   in T.unlines updated
  where
    goOutside :: [Text] -> [Text]
    goOutside [] = []
    goOutside (l : rest)
      | isLibraryHeader l = l : goInLibrary rest
      | otherwise = l : goOutside rest

    goInLibrary :: [Text] -> [Text]
    goInLibrary [] = []
    goInLibrary (l : rest)
      | isTopLevelStanza l = l : goOutside rest
      | "exposed-modules:" `T.isPrefixOf` T.stripStart l =
          let baseIndent = leadingSpaces l
              fieldIndent = T.replicate baseIndent " "
              modIndent = T.replicate (baseIndent + 2) " "
              headerLine = fieldIndent <> "exposed-modules:"
              modLines = map (modIndent <>) modules
              remaining = dropExposedEntries baseIndent rest
           in (headerLine : modLines) <> remaining
      | otherwise = l : goInLibrary rest

    dropExposedEntries :: Int -> [Text] -> [Text]
    dropExposedEntries _ [] = []
    dropExposedEntries baseIndent allLines@(l : rest)
      | T.null (T.strip l) = case rest of
          (nextL : _)
            | not (T.null (T.strip nextL))
                && leadingSpaces nextL > baseIndent
                && not (isFieldLine nextL) ->
                dropExposedEntries baseIndent rest
          _ -> allLines
      | leadingSpaces l > baseIndent && not (isFieldLine l) =
          dropExposedEntries baseIndent rest
      | otherwise = allLines

    isFieldLine :: Text -> Bool
    isFieldLine l =
      let stripped = T.stripStart l
       in ":" `T.isInfixOf` stripped && not (T.all isSpace stripped)

-- | Sync the library @exposed-modules:@ stanza in the project's @.cabal@ file with @src/**/*.hs@.
syncCabalExposedModules :: FilePath -> IO (Maybe FilePath)
syncCabalExposedModules targetDir = do
  mCabal <- findCabalFile targetDir
  case mCabal of
    Nothing -> pure Nothing
    Just cabalPath -> do
      modules <- discoverSourceModules targetDir
      original <- TIO.readFile cabalPath
      let updated = rewriteExposedModules modules original
      if updated /= original
        then TIO.writeFile cabalPath updated
        else pure ()
      pure (Just cabalPath)

insertBeforeMarker :: Text -> Text -> Text -> Maybe Text
insertBeforeMarker marker lineToInsert content
  | lineToInsert `elem` map T.stripEnd (T.lines content) = Nothing
  | otherwise = go [] (T.lines content)
  where
    go :: [Text] -> [Text] -> Maybe Text
    go _ [] = Nothing
    go acc (l : rest)
      | T.strip l == marker =
          let indent = T.takeWhile (== ' ') l
              inserted = indent <> T.stripStart lineToInsert
           in Just (T.unlines (reverse acc <> [inserted, l] <> rest))
      | otherwise = go (l : acc) rest

applyMarkerUpdates :: [(Text, Text)] -> Text -> Maybe Text
applyMarkerUpdates pairs initial =
  let (changed, finalTxt) = foldl' step (False, initial) pairs
   in if changed then Just finalTxt else Nothing
  where
    step :: (Bool, Text) -> (Text, Text) -> (Bool, Text)
    step (accChanged, txt) (marker, lineToInsert) =
      case insertBeforeMarker marker lineToInsert txt of
        Nothing -> (accChanged, txt)
        Just nextTxt -> (True, nextTxt)

-- | Automatically wire a newly generated resource into @AppServiceProvider.hs@ and @Routes/Api.hs@.
wireResourceIntoProject :: FilePath -> Text -> Text -> IO [FilePath]
wireResourceIntoProject targetDir nsRaw entityRaw = do
  let ns = toPascalCase nsRaw
      entity = toPascalCase entityRaw
      plural = toKebabCase entity <> "s"
      providerPath = targetDir </> "src" </> T.unpack ns </> "Providers" </> "AppServiceProvider.hs"
      routesPath = targetDir </> "src" </> T.unpack ns </> "Routes" </> "Api.hs"

      providerPairs =
        [ ("-- [ask:provider-imports]", "import " <> ns <> ".Services." <> entity <> "Service (register" <> entity <> "Service)")
        , ("-- [ask:providers]", "register" <> entity <> "Service")
        ]
      routesPairs =
        [ ("-- [ask:route-imports]", "import " <> ns <> ".Controllers." <> entity <> "Controller qualified as " <> entity <> "Controller")
        , ("-- [ask:routes]", "apiResource \"/" <> plural <> "\" " <> entity <> "Controller.resource")
        ]

  wiredProvider <- updateFileIfPresent providerPath providerPairs
  wiredRoutes <- updateFileIfPresent routesPath routesPairs
  pure (wiredProvider <> wiredRoutes)
  where
    updateFileIfPresent :: FilePath -> [(Text, Text)] -> IO [FilePath]
    updateFileIfPresent path pairs = do
      exists <- doesFileExist path
      if not exists
        then pure []
        else do
          content <- TIO.readFile path
          case applyMarkerUpdates pairs content of
            Nothing -> pure []
            Just updated -> do
              TIO.writeFile path updated
              pure [path]
