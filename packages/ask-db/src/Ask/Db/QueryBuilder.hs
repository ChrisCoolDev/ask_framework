module Ask.Db.QueryBuilder
  ( Condition (..)
  , SortDirection (..)
  , SelectQuery (..)
  , fromTable
  , selectCols
  , whereCond
  , whereEq
  , whereNeq
  , whereGt
  , whereGte
  , whereLt
  , whereLte
  , whereLike
  , whereNull
  , whereNotNull
  , orderByCol
  , limitRows
  , offsetRows
  , quoteIdent
  , renderSelect
  , renderInsert
  , renderUpdate
  , renderDelete
  , runSelect
  , runInsert
  , runUpdate
  , runDelete
  ) where

import Ask.Db.Connection (DbConnection (..), executeSql, queryRows)
import Ask.Db.Types (FromSqlRow, SqlDialect (..), SqlValue, ToSqlValue (..))
import Data.Int (Int64)
import Data.Text (Text)
import Data.Text qualified as T

-- | Filter condition for SQL @WHERE@ clauses.
data Condition
  = CondEq !Text !SqlValue
  | CondNeq !Text !SqlValue
  | CondGt !Text !SqlValue
  | CondGte !Text !SqlValue
  | CondLt !Text !SqlValue
  | CondLte !Text !SqlValue
  | CondLike !Text !Text
  | CondIsNull !Text
  | CondIsNotNull !Text
  deriving stock (Eq, Show)

-- | Column sort order.
data SortDirection
  = Asc
  | Desc
  deriving stock (Eq, Show)

-- | Structured, driver-agnostic @SELECT@ query builder.
data SelectQuery = SelectQuery
  { table :: !Text
  , columns :: ![Text]
  , conditions :: ![Condition]
  , orderBy :: ![(Text, SortDirection)]
  , limitVal :: !(Maybe Int)
  , offsetVal :: !(Maybe Int)
  }
  deriving stock (Eq, Show)

-- | Start a @SELECT@ query targeting the given table.
fromTable :: Text -> SelectQuery
fromTable tbl =
  SelectQuery
    { table = tbl
    , columns = []
    , conditions = []
    , orderBy = []
    , limitVal = Nothing
    , offsetVal = Nothing
    }

selectCols :: [Text] -> SelectQuery -> SelectQuery
selectCols cols q = q {columns = cols}

whereCond :: Condition -> SelectQuery -> SelectQuery
whereCond cond q = q {conditions = q.conditions <> [cond]}

whereEq :: ToSqlValue a => Text -> a -> SelectQuery -> SelectQuery
whereEq colName val = whereCond (CondEq colName (toSqlValue val))

whereNeq :: ToSqlValue a => Text -> a -> SelectQuery -> SelectQuery
whereNeq colName val = whereCond (CondNeq colName (toSqlValue val))

whereGt :: ToSqlValue a => Text -> a -> SelectQuery -> SelectQuery
whereGt colName val = whereCond (CondGt colName (toSqlValue val))

whereGte :: ToSqlValue a => Text -> a -> SelectQuery -> SelectQuery
whereGte colName val = whereCond (CondGte colName (toSqlValue val))

whereLt :: ToSqlValue a => Text -> a -> SelectQuery -> SelectQuery
whereLt colName val = whereCond (CondLt colName (toSqlValue val))

whereLte :: ToSqlValue a => Text -> a -> SelectQuery -> SelectQuery
whereLte colName val = whereCond (CondLte colName (toSqlValue val))

whereLike :: Text -> Text -> SelectQuery -> SelectQuery
whereLike colName pat = whereCond (CondLike colName pat)

whereNull :: Text -> SelectQuery -> SelectQuery
whereNull colName = whereCond (CondIsNull colName)

whereNotNull :: Text -> SelectQuery -> SelectQuery
whereNotNull colName = whereCond (CondIsNotNull colName)

orderByCol :: Text -> SortDirection -> SelectQuery -> SelectQuery
orderByCol colName dir q = q {orderBy = q.orderBy <> [(colName, dir)]}

limitRows :: Int -> SelectQuery -> SelectQuery
limitRows n q = q {limitVal = Just n}

offsetRows :: Int -> SelectQuery -> SelectQuery
offsetRows n q = q {offsetVal = Just n}

-- | Double-quote a SQL identifier, escaping embedded double quotes.
quoteIdent :: Text -> Text
quoteIdent ident = "\"" <> T.replace "\"" "\"\"" ident <> "\""

renderPlaceholder :: SqlDialect -> Int -> Text
renderPlaceholder dialect idx = case dialect of
  SqliteDialect -> "?"
  PostgresDialect -> "$" <> T.pack (show idx)

renderCondition :: SqlDialect -> Int -> Condition -> (Text, [SqlValue], Int)
renderCondition dialect idx cond = case cond of
  CondEq c v -> (quoteIdent c <> " = " <> ph, [v], idx + 1)
  CondNeq c v -> (quoteIdent c <> " != " <> ph, [v], idx + 1)
  CondGt c v -> (quoteIdent c <> " > " <> ph, [v], idx + 1)
  CondGte c v -> (quoteIdent c <> " >= " <> ph, [v], idx + 1)
  CondLt c v -> (quoteIdent c <> " < " <> ph, [v], idx + 1)
  CondLte c v -> (quoteIdent c <> " <= " <> ph, [v], idx + 1)
  CondLike c pat -> (quoteIdent c <> " LIKE " <> ph, [toSqlValue pat], idx + 1)
  CondIsNull c -> (quoteIdent c <> " IS NULL", [], idx)
  CondIsNotNull c -> (quoteIdent c <> " IS NOT NULL", [], idx)
  where
    ph = renderPlaceholder dialect idx

renderWhereClause :: SqlDialect -> Int -> [Condition] -> (Text, [SqlValue], Int)
renderWhereClause _ startIdx [] = ("", [], startIdx)
renderWhereClause dialect startIdx conds =
  let go curIdx [] = ([], [], curIdx)
      go curIdx (c : cs) =
        let (frag, vals, nextIdx) = renderCondition dialect curIdx c
            (restFrags, restVals, finalIdx) = go nextIdx cs
         in (frag : restFrags, vals <> restVals, finalIdx)
      (frags, params, endIdx) = go startIdx conds
   in (" WHERE " <> T.intercalate " AND " frags, params, endIdx)

-- | Render a 'SelectQuery' into dialect-specific SQL and bind parameters.
renderSelect :: SqlDialect -> SelectQuery -> (Text, [SqlValue])
renderSelect dialect q =
  let colsSql = case q.columns of
        [] -> "*"
        cs -> T.intercalate ", " (map quoteIdent cs)
      (whereSql, params, _) = renderWhereClause dialect 1 q.conditions
      orderSql = case q.orderBy of
        [] -> ""
        ords ->
          " ORDER BY "
            <> T.intercalate
              ", "
              ( map
                  ( \(c, dir) ->
                      quoteIdent c <> case dir of Asc -> " ASC"; Desc -> " DESC"
                  )
                  ords
              )
      limitSql = case q.limitVal of
        Nothing -> ""
        Just n -> " LIMIT " <> T.pack (show n)
      offsetSql = case q.offsetVal of
        Nothing -> ""
        Just n -> " OFFSET " <> T.pack (show n)
      sql =
        "SELECT "
          <> colsSql
          <> " FROM "
          <> quoteIdent q.table
          <> whereSql
          <> orderSql
          <> limitSql
          <> offsetSql
   in (sql, params)

-- | Render an @INSERT INTO@ statement into dialect-specific SQL and parameters.
renderInsert :: SqlDialect -> Text -> [(Text, SqlValue)] -> (Text, [SqlValue])
renderInsert _ tbl [] = ("INSERT INTO " <> quoteIdent tbl <> " DEFAULT VALUES", [])
renderInsert dialect tbl colsVals =
  let colsSql = T.intercalate ", " (map (quoteIdent . fst) colsVals)
      placeholders =
        T.intercalate
          ", "
          (zipWith (\idx _ -> renderPlaceholder dialect idx) [1 ..] colsVals)
      params = map snd colsVals
      sql =
        "INSERT INTO "
          <> quoteIdent tbl
          <> " ("
          <> colsSql
          <> ") VALUES ("
          <> placeholders
          <> ")"
   in (sql, params)

-- | Render an @UPDATE@ statement with numbered placeholders spanning @SET@ and @WHERE@.
renderUpdate ::
  SqlDialect ->
  Text ->
  [(Text, SqlValue)] ->
  [Condition] ->
  (Text, [SqlValue])
renderUpdate dialect tbl assignments conds =
  let indexedAssigns = zip [1 ..] assignments
      setSql =
        T.intercalate
          ", "
          ( map
              (\(idx, (c, _)) -> quoteIdent c <> " = " <> renderPlaceholder dialect idx)
              indexedAssigns
          )
      setParams = map snd assignments
      nextIdx = length assignments + 1
      (whereSql, whereParams, _) = renderWhereClause dialect nextIdx conds
      sql = "UPDATE " <> quoteIdent tbl <> " SET " <> setSql <> whereSql
   in (sql, setParams <> whereParams)

-- | Render a @DELETE FROM@ statement into dialect-specific SQL and parameters.
renderDelete :: SqlDialect -> Text -> [Condition] -> (Text, [SqlValue])
renderDelete dialect tbl conds =
  let (whereSql, params, _) = renderWhereClause dialect 1 conds
   in ("DELETE FROM " <> quoteIdent tbl <> whereSql, params)

-- | Execute a 'SelectQuery' on a 'DbConnection'.
runSelect :: FromSqlRow a => DbConnection -> SelectQuery -> IO [a]
runSelect conn q =
  let (sql, params) = renderSelect conn.dialect q
   in queryRows conn sql params

-- | Execute an @INSERT@ on a 'DbConnection' and return rows affected.
runInsert :: DbConnection -> Text -> [(Text, SqlValue)] -> IO Int64
runInsert conn tbl colsVals =
  let (sql, params) = renderInsert conn.dialect tbl colsVals
   in executeSql conn sql params

-- | Execute an @UPDATE@ on a 'DbConnection' and return rows affected.
runUpdate :: DbConnection -> Text -> [(Text, SqlValue)] -> [Condition] -> IO Int64
runUpdate conn tbl assignments conds =
  let (sql, params) = renderUpdate conn.dialect tbl assignments conds
   in executeSql conn sql params

-- | Execute a @DELETE@ on a 'DbConnection' and return rows affected.
runDelete :: DbConnection -> Text -> [Condition] -> IO Int64
runDelete conn tbl conds =
  let (sql, params) = renderDelete conn.dialect tbl conds
   in executeSql conn sql params
