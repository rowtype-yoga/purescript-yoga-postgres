-- | Yoga.Postgres.Schema's runners for Go's `IO`: build the query with Schema, run it here.
module Yoga.Postgres.Schema.IO
  ( runQuery
  , runQueryOne
  , runExecute
  , runQueryTx
  , runExecuteTx
  ) where

import Prelude

import Data.Array as Array
import Data.Either (either)
import Data.Maybe (Maybe(..))
import Effect.Exception (error)
import Foreign (Foreign)
import Go.IO (IO, throwIO)
import Prim.RowList (class RowToList)
import Type.Proxy (Proxy(..))
import Yoga.JSON (class ReadForeign)
import Yoga.Postgres as PG
import Yoga.Postgres.IO as PGIO
import Yoga.Postgres.Schema (class ParamsToArray, Q(..), decodeRow, decodeRows, paramsToArray, replaceNamedParams)

runQuery
  :: forall tables result params paramsRL stage
   . RowToList params paramsRL
  => ParamsToArray paramsRL params
  => ReadForeign { | result }
  => PG.Connection
  -> { | params }
  -> Q tables result params stage
  -> IO (Array { | result })
runQuery conn params q = do
  let { sql, values } = statement @paramsRL params q
  result <- PGIO.query sql values conn
  decodeRows result.rows # either decodeFailed pure

runQueryOne
  :: forall tables result params paramsRL stage
   . RowToList params paramsRL
  => ParamsToArray paramsRL params
  => ReadForeign { | result }
  => PG.Connection
  -> { | params }
  -> Q tables result params stage
  -> IO (Maybe { | result })
runQueryOne conn params q = do
  let { sql, values } = statement @paramsRL params q
  found <- PGIO.queryOne sql values conn
  case found of
    Nothing -> pure Nothing
    Just row -> decodeRow row # either decodeFailed (pure <<< Just)

runExecute
  :: forall tables params paramsRL stage
   . RowToList params paramsRL
  => ParamsToArray paramsRL params
  => PG.Connection
  -> { | params }
  -> Q tables () params stage
  -> IO Int
runExecute conn params q = do
  let { sql, values } = statement @paramsRL params q
  PGIO.execute sql values conn

runQueryTx
  :: forall tables result params paramsRL stage
   . RowToList params paramsRL
  => ParamsToArray paramsRL params
  => ReadForeign { | result }
  => PG.Transaction
  -> { | params }
  -> Q tables result params stage
  -> IO (Array { | result })
runQueryTx txn params q = do
  let { sql, values } = statement @paramsRL params q
  result <- PGIO.txQuery sql values txn
  decodeRows result.rows # either decodeFailed pure

runExecuteTx
  :: forall tables params paramsRL stage
   . RowToList params paramsRL
  => ParamsToArray paramsRL params
  => PG.Transaction
  -> { | params }
  -> Q tables () params stage
  -> IO Int
runExecuteTx txn params q = do
  let { sql, values } = statement @paramsRL params q
  PGIO.txExecute sql values txn

-- | The query's SQL with its named parameters numbered, and every parameter's value.
statement
  :: forall @paramsRL tables result params stage
   . ParamsToArray paramsRL params
  => { | params }
  -> Q tables result params stage
  -> { sql :: PG.SQL, values :: Array PG.PGValue }
statement params (Q q) = { sql: PG.SQL numbered.sql, values: q.values <> numbered.values }
  where
  named :: Array { name :: String, value :: Foreign }
  named = paramsToArray (Proxy :: Proxy paramsRL) params
  numbered = replaceNamedParams (Array.length q.values) named q.sql

decodeFailed :: forall e a. Show e => e -> IO a
decodeFailed errs = throwIO (error ("Row decode failed: " <> show errs))
