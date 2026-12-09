module Ask.Db.Postgres
  ( postgresDriverName
  , PostgresConfig (..)
  , defaultPostgresConfig
  , postgresConfigFromEnv
  , openPostgresDb
  , withPostgresDb
  , postgresFromEnv
  , encodePgParam
  , decodePgField
  , decodePgBytea
  , parseAffectedRows
  ) where

import Ask.Core (Config, getIntOr, getTextOr)
import Ask.Db.Connection
  ( DbConnection (..)
  , DbHandle (..)
  , closeDbHandle
  , lookupActiveTx
  , newTxRegistry
  , withActiveTx
  , withNestedSavepoint
  )
import Ask.Db.Types (DbError (..), SqlDialect (..), SqlRow, SqlValue (..))
import Control.Concurrent (myThreadId)
import Control.Exception (SomeException, bracket, mask, onException, throwIO, try)
import Data.Bits (shiftL, (.|.))
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BS8
import Data.Char (isDigit)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.Int (Int64)
import Data.Maybe (fromMaybe)
import Data.Pool (Pool)
import Data.Pool qualified as Pool
import Data.Scientific (FPFormat (Fixed), Scientific, formatScientific)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Word (Word8)
import Database.PostgreSQL.LibPQ qualified as PQ
import Text.Read (readMaybe)

postgresDriverName :: String
postgresDriverName = "postgres"

-- | Configuration for opening a pooled PostgreSQL 'DbHandle'.
data PostgresConfig = PostgresConfig
  { connectionString :: !BS.ByteString
  , poolMaxConnections :: !Int
  , poolIdleTimeoutSeconds :: !Double
  , connectTimeoutSeconds :: !(Maybe Int)
  }
  deriving stock (Eq, Show)

-- | Sensible production defaults: 16 pooled connections, 60s idle timeout, 10s connect timeout.
defaultPostgresConfig :: Text -> PostgresConfig
defaultPostgresConfig connStr =
  PostgresConfig
    { connectionString = TE.encodeUtf8 connStr
    , poolMaxConnections = 16
    , poolIdleTimeoutSeconds = 60.0
    , connectTimeoutSeconds = Just 10
    }

-- | Build 'PostgresConfig' from environment 'Config':
-- @DATABASE_URL@, @DB_POOL_SIZE@, @DB_POOL_IDLE_TIMEOUT@, @DB_CONNECT_TIMEOUT@.
postgresConfigFromEnv :: Text -> Config -> PostgresConfig
postgresConfigFromEnv defaultUrl cfg =
  let url = getTextOr "DATABASE_URL" defaultUrl cfg
      poolSize = either (const 16) (max 1) (getIntOr "DB_POOL_SIZE" 16 cfg)
      idleSecs = either (const 60) (max 1) (getIntOr "DB_POOL_IDLE_TIMEOUT" 60 cfg)
      connTimeout = case getIntOr "DB_CONNECT_TIMEOUT" 10 cfg of
        Right n | n > 0 -> Just n
        _ -> Just 10
   in (defaultPostgresConfig url)
        { poolMaxConnections = poolSize
        , poolIdleTimeoutSeconds = fromIntegral idleSecs
        , connectTimeoutSeconds = connTimeout
        }

appendConnectTimeout :: Maybe Int -> BS.ByteString -> BS.ByteString
appendConnectTimeout Nothing raw = raw
appendConnectTimeout (Just secs) raw
  | "connect_timeout" `BS.isInfixOf` raw = raw
  | "://" `BS.isInfixOf` raw =
      let sep = if BS8.elem '?' raw then "&" else "?"
       in raw <> sep <> "connect_timeout=" <> BS8.pack (show secs)
  | otherwise =
      if BS.null raw
        then "connect_timeout=" <> BS8.pack (show secs)
        else raw <> " connect_timeout=" <> BS8.pack (show secs)

-- | Encode a backend-agnostic 'SqlValue' into a @libpq@ parameter tuple.
encodePgParam :: SqlValue -> Maybe (PQ.Oid, BS.ByteString, PQ.Format)
encodePgParam val = case val of
  SqlNull -> Nothing
  SqlInteger n -> Just (PQ.Oid 0, BS8.pack (show n), PQ.Text)
  SqlDouble d -> Just (PQ.Oid 0, BS8.pack (show d), PQ.Text)
  SqlNumeric s -> Just (PQ.Oid 1700, BS8.pack (formatScientific Fixed Nothing s), PQ.Text)
  SqlText t -> Just (PQ.Oid 0, TE.encodeUtf8 t, PQ.Text)
  SqlBool b -> Just (PQ.Oid 0, if b then "t" else "f", PQ.Text)
  SqlBlob bs -> Just (PQ.Oid 17, bs, PQ.Binary)

-- | Decode PostgreSQL hex-encoded @bytea@ values (@\\x...@) into raw bytes in O(n) time and O(1) stack.
decodePgBytea :: BS.ByteString -> BS.ByteString
decodePgBytea raw = case BS.stripPrefix "\\x" raw of
  Nothing -> raw
  Just hexBytes ->
    let len = BS.length hexBytes
     in if odd len || not (BS.all isHexByte hexBytes)
          then raw
          else fst (BS.unfoldrN (len `div` 2) (stepHex hexBytes len) 0)
  where
    isHexByte :: Word8 -> Bool
    isHexByte w =
      (w >= 48 && w <= 57)
        || (w >= 65 && w <= 70)
        || (w >= 97 && w <= 102)

    hexNibbleUnsafe :: Word8 -> Word8
    hexNibbleUnsafe w
      | w >= 48 && w <= 57 = w - 48
      | w >= 65 && w <= 70 = w - 55
      | otherwise = w - 87

    stepHex :: BS.ByteString -> Int -> Int -> Maybe (Word8, Int)
    stepHex bs len idx
      | idx + 1 >= len = Nothing
      | otherwise =
          let hi = hexNibbleUnsafe (BS.index bs idx)
              lo = hexNibbleUnsafe (BS.index bs (idx + 1))
           in Just ((hi `shiftL` 4) .|. lo, idx + 2)

-- | Decode a PostgreSQL text-format result field into 'SqlValue' using its column OID.
decodePgField :: PQ.Oid -> Maybe BS.ByteString -> SqlValue
decodePgField _ Nothing = SqlNull
decodePgField (PQ.Oid oid) (Just bs) = case oid of
  16 -> case BS8.map toLowerAscii bs of
    "t" -> SqlBool True
    "true" -> SqlBool True
    "1" -> SqlBool True
    "f" -> SqlBool False
    "false" -> SqlBool False
    "0" -> SqlBool False
    _ -> SqlText (TE.decodeUtf8Lenient bs)
  20 -> parseIntOrText bs
  21 -> parseIntOrText bs
  23 -> parseIntOrText bs
  700 -> parseDoubleOrText bs
  701 -> parseDoubleOrText bs
  1700 -> parseNumericOrText bs
  17 -> SqlBlob (decodePgBytea bs)
  _ -> SqlText (TE.decodeUtf8Lenient bs)
  where
    toLowerAscii c
      | c >= 'A' && c <= 'Z' = toEnum (fromEnum c + 32)
      | otherwise = c

    parseIntOrText raw = case readMaybe @Int64 (BS8.unpack raw) of
      Just n -> SqlInteger n
      Nothing -> SqlText (TE.decodeUtf8Lenient raw)

    parseDoubleOrText raw = case readMaybe @Double (BS8.unpack raw) of
      Just d -> SqlDouble d
      Nothing -> SqlText (TE.decodeUtf8Lenient raw)

    parseNumericOrText raw = case readMaybe @Scientific (BS8.unpack raw) of
      Just s -> SqlNumeric s
      Nothing -> SqlText (TE.decodeUtf8Lenient raw)

-- | Parse affected row count from @PQ.cmdTuples@.
parseAffectedRows :: Maybe BS.ByteString -> Int64
parseAffectedRows Nothing = 0
parseAffectedRows (Just bs) =
  let txt = BS8.unpack (BS8.takeWhile isDigit bs)
   in fromMaybe 0 (readMaybe txt)

connectionErrorText :: PQ.Connection -> Text -> IO Text
connectionErrorText conn fallback = do
  mErr <- PQ.errorMessage conn
  pure $ case mErr of
    Nothing -> fallback
    Just bs
      | BS.null bs -> fallback
      | otherwise -> T.strip (TE.decodeUtf8Lenient bs)

resultErrorText :: PQ.Connection -> PQ.Result -> Text -> IO Text
resultErrorText conn res fallback = do
  mResErr <- PQ.resultErrorMessage res
  case mResErr of
    Just bs | not (BS.null bs) -> pure (T.strip (TE.decodeUtf8Lenient bs))
    _ -> connectionErrorText conn fallback

expectResult :: PQ.Connection -> Maybe PQ.Result -> [PQ.ExecStatus] -> IO PQ.Result
expectResult conn Nothing _ = do
  msg <- connectionErrorText conn "PostgreSQL query returned no result"
  throwIO (DbQueryError msg)
expectResult conn (Just res) allowedStatuses = do
  st <- PQ.resultStatus res
  if st `elem` allowedStatuses
    then pure res
    else do
      msg <- resultErrorText conn res ("Unexpected PostgreSQL result status: " <> T.pack (show st))
      throwIO (DbQueryError msg)

extractRows :: PQ.Result -> IO [SqlRow]
extractRows res = do
  nRows <- PQ.ntuples res
  nCols <- PQ.nfields res
  if nRows <= 0 || nCols <= 0
    then pure []
    else do
      colTypes <- mapM (PQ.ftype res) [0 .. nCols - 1]
      mapM (extractRow colTypes) [0 .. nRows - 1]
  where
    extractRow colTypes rowIdx =
      mapM
        ( \(colIdx, colOid) -> do
            mVal <- PQ.getvalue res rowIdx colIdx
            pure (decodePgField colOid mVal)
        )
        (zip [0 ..] colTypes)

mkConn :: PQ.Connection -> DbConnection
mkConn conn =
  DbConnection
    { dialect = PostgresDialect
    , queryRaw = \sql params -> do
        mRes <- PQ.execParams conn (TE.encodeUtf8 sql) (map encodePgParam params) PQ.Text
        res <- expectResult conn mRes [PQ.TuplesOk, PQ.CommandOk]
        st <- PQ.resultStatus res
        if st == PQ.TuplesOk
          then extractRows res
          else pure []
    , execRaw = \sql params -> do
        mRes <- PQ.execParams conn (TE.encodeUtf8 sql) (map encodePgParam params) PQ.Text
        res <- expectResult conn mRes [PQ.CommandOk, PQ.TuplesOk]
        parseAffectedRows <$> PQ.cmdTuples res
    , execBatch = \sql -> do
        mRes <- PQ.exec conn (TE.encodeUtf8 sql)
        _ <- expectResult conn mRes [PQ.CommandOk, PQ.TuplesOk, PQ.EmptyQuery]
        pure ()
    }

createPgConnection :: PostgresConfig -> IO PQ.Connection
createPgConnection cfg = do
  let connStr = appendConnectTimeout cfg.connectTimeoutSeconds cfg.connectionString
  conn <- PQ.connectdb connStr
  st <- PQ.status conn
  if st == PQ.ConnectionOk
    then pure conn
    else do
      msg <- connectionErrorText conn "Failed to connect to PostgreSQL"
      PQ.finish conn
      throwIO (DbQueryError msg)

withPooledConn :: IORef Bool -> Pool PQ.Connection -> (PQ.Connection -> IO a) -> IO a
withPooledConn closedRef pool action = do
  isClosed <- readIORef closedRef
  if isClosed
    then throwIO (DbQueryError "PostgreSQL database handle is closed")
    else mask $ \restore -> do
      (conn, localPool) <- Pool.takeResource pool
      res <-
        restore (action conn) `onException` do
          st <- try @SomeException (PQ.status conn)
          case st of
            Right PQ.ConnectionOk -> Pool.putResource localPool conn
            _ -> Pool.destroyResource pool localPool conn
      stAfter <- PQ.status conn
      if stAfter == PQ.ConnectionOk
        then Pool.putResource localPool conn
        else Pool.destroyResource pool localPool conn
      pure res

execSimple :: PQ.Connection -> BS.ByteString -> IO ()
execSimple conn sql = do
  mRes <- PQ.exec conn sql
  _ <- expectResult conn mRes [PQ.CommandOk, PQ.TuplesOk]
  pure ()

-- | Open a thread-safe, pooled PostgreSQL 'DbHandle'.
openPostgresDb :: PostgresConfig -> IO DbHandle
openPostgresDb cfg = do
  pool <-
    Pool.newPool
      ( Pool.defaultPoolConfig
          (createPgConnection cfg)
          PQ.finish
          cfg.poolIdleTimeoutSeconds
          (max 1 cfg.poolMaxConnections)
      )
  closedRef <- newIORef False
  txReg <- newTxRegistry
  pure
    DbHandle
      { dialect = PostgresDialect
      , withConnection = \action -> do
          mActive <- lookupActiveTx txReg
          case mActive of
            Just (txConn, _) -> action txConn
            Nothing -> withPooledConn closedRef pool (\conn -> action (mkConn conn))
      , withTransaction = \action -> do
          mNested <- withNestedSavepoint txReg action
          case mNested of
            Just res -> pure res
            Nothing -> do
              isClosed <- readIORef closedRef
              if isClosed
                then throwIO (DbQueryError "PostgreSQL database handle is closed")
                else mask $ \restore -> do
                  (conn, localPool) <- Pool.takeResource pool
                  let abortAndRelease = do
                        rbRes <- try @SomeException (execSimple conn "ROLLBACK;")
                        st <- try @SomeException (PQ.status conn)
                        case (rbRes, st) of
                          (Right (), Right PQ.ConnectionOk) -> Pool.putResource localPool conn
                          _ -> Pool.destroyResource pool localPool conn
                  execSimple conn "BEGIN;" `onException` Pool.destroyResource pool localPool conn
                  tid <- myThreadId
                  let txConn = mkConn conn
                  res <- restore (withActiveTx txReg tid txConn (action txConn)) `onException` abortAndRelease
                  execSimple conn "COMMIT;" `onException` abortAndRelease
                  stAfter <- PQ.status conn
                  if stAfter == PQ.ConnectionOk
                    then Pool.putResource localPool conn
                    else Pool.destroyResource pool localPool conn
                  pure res
      , closeDb = do
          shouldDestroy <- atomicModifyIORef' closedRef $ \alreadyClosed ->
            if alreadyClosed
              then (True, False)
              else (True, True)
          if shouldDestroy
            then Pool.destroyAllResources pool
            else pure ()
      }

-- | Open a pooled PostgreSQL 'DbHandle', run an action, and guarantee cleanup.
withPostgresDb :: PostgresConfig -> (DbHandle -> IO a) -> IO a
withPostgresDb cfg = bracket (openPostgresDb cfg) closeDbHandle

-- | Open a pooled PostgreSQL 'DbHandle' reading @DATABASE_URL@ and pool settings from 'Config'.
postgresFromEnv :: Text -> Config -> IO DbHandle
postgresFromEnv defaultUrl cfg = openPostgresDb (postgresConfigFromEnv defaultUrl cfg)
