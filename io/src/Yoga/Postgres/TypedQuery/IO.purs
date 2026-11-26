-- | Yoga.Postgres.TypedQuery for Go's `IO`: yoga-sql-types queries, their parameters taken
-- | from a record and their rows read with yoga-json.
module Yoga.Postgres.TypedQuery.IO
  ( executeSql
  , executeSqlRaw
  , executeSqlOne
  , executeMutation
  ) where

import Prelude

import Data.Either (Either)
import Data.Map (Map)
import Data.Maybe (Maybe(..))
import Data.Traversable (traverse)
import Data.Bifunctor (lmap)
import Go.IO (IO)
import Heterogeneous.Folding (class HFoldlWithIndex)
import Yoga.JSON (class ReadForeign)
import Yoga.JSON as JSON
import Yoga.Postgres as PG
import Yoga.Postgres.IO as PGIO
import Yoga.SQL.PostgresTypes (SQLParameter, SQLQuery, TurnIntoSQLParam, argsFor, sqlQueryToString)

-- | Runs the query and reads every row it returns as a `result`.
executeSql
  :: forall @params @result
   . HFoldlWithIndex TurnIntoSQLParam (Map String SQLParameter) { | params } (Map String SQLParameter)
  => ReadForeign result
  => SQLQuery params
  -> { | params }
  -> PG.Connection
  -> IO (Either String (Array result))
executeSql sqlQuery params conn = executeSqlRaw sqlQuery params conn <#> _.rows >>> traverse readRow
  where
  readRow row = JSON.read row # lmap show

executeSqlRaw
  :: forall @params
   . HFoldlWithIndex TurnIntoSQLParam (Map String SQLParameter) { | params } (Map String SQLParameter)
  => SQLQuery params
  -> { | params }
  -> PG.Connection
  -> IO PG.QueryResult
executeSqlRaw sqlQuery params conn = PGIO.query (PG.SQL (sqlQueryToString sqlQuery)) parameters conn
  where
  parameters = argsFor sqlQuery params <#> PG.unsafePGValue

-- | The row, when the query returns exactly one.
executeSqlOne
  :: forall @params @result
   . HFoldlWithIndex TurnIntoSQLParam (Map String SQLParameter) { | params } (Map String SQLParameter)
  => ReadForeign result
  => SQLQuery params
  -> { | params }
  -> PG.Connection
  -> IO (Either String (Maybe result))
executeSqlOne sqlQuery params conn = executeSql @params @result sqlQuery params conn <#> map onlyRow
  where
  onlyRow = case _ of
    [ row ] -> Just row
    _ -> Nothing

-- | How many rows the statement changed.
executeMutation
  :: forall @params
   . HFoldlWithIndex TurnIntoSQLParam (Map String SQLParameter) { | params } (Map String SQLParameter)
  => SQLQuery params
  -> { | params }
  -> PG.Connection
  -> IO Int
executeMutation sqlQuery params conn = executeSqlRaw sqlQuery params conn <#> _.count
