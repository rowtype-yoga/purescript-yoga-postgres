-- | Yoga.Postgres for Go's `IO`: the same operations, each running on the goroutine of the
-- | `IO` action that runs it, which waits for Postgres while every other goroutine carries on.
-- | Connections, statements and parameters are Yoga.Postgres's.
module Yoga.Postgres.IO
  ( postgres
  , query
  , querySimple
  , queryOne
  , queryOneSimple
  , unsafe
  , execute
  , executeSimple
  , begin
  , commit
  , rollback
  , withTransaction
  , txQuery
  , txQuerySimple
  , txExecute
  , end
  , listen
  , unlisten
  , notify
  , prepare
  , executePrepared
  , deallocate
  , ping
  ) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe, maybe)
import Data.Newtype (un)
import Effect.Exception (error)
import Effect.Uncurried (runEffectFn1, runEffectFn2, runEffectFn3)
import Go.IO (onException, throwIO)
import Go.IO.Internal (IO(..))
import Prim.Row (class Union)
import Yoga.Postgres (Channel, Connection, Notification, PGValue, PostgresConfigImpl, QueryResult, Row, SQL, StatementName, Transaction)
import Yoga.Postgres as PG

postgres :: forall opts opts_. Union opts opts_ PostgresConfigImpl => { | opts } -> IO Connection
postgres opts = IO (PG.postgres opts)

query :: SQL -> Array PGValue -> Connection -> IO QueryResult
query sql params conn = IO (runEffectFn3 PG.queryBlockingImpl conn sql params)

querySimple :: SQL -> Connection -> IO QueryResult
querySimple sql = query sql []

queryOne :: SQL -> Array PGValue -> Connection -> IO (Maybe Row)
queryOne sql params conn = query sql params conn <#> _.rows >>> Array.head

queryOneSimple :: SQL -> Connection -> IO (Maybe Row)
queryOneSimple sql = queryOne sql []

-- | The one row the statement returns. It throws when there is none.
unsafe :: SQL -> Array PGValue -> Connection -> IO Row
unsafe sql params conn = queryOne sql params conn >>= maybe noRow pure
  where
  noRow = throwIO (error "Expected exactly one row, got zero")

-- | How many rows the statement changed.
execute :: SQL -> Array PGValue -> Connection -> IO Int
execute sql params conn = query sql params conn <#> _.count

executeSimple :: SQL -> Connection -> IO Int
executeSimple sql = execute sql []

begin :: Connection -> IO Transaction
begin conn = IO (runEffectFn1 PG.beginBlockingImpl conn)

commit :: Transaction -> IO Unit
commit txn = IO (runEffectFn1 PG.commitBlockingImpl txn)

rollback :: Transaction -> IO Unit
rollback txn = IO (runEffectFn1 PG.rollbackBlockingImpl txn)

-- | Runs the action in a transaction: it commits when the action returns and rolls back when
-- | it throws.
withTransaction :: forall a. (Transaction -> IO a) -> Connection -> IO a
withTransaction operation conn = do
  txn <- begin conn
  result <- operation txn `onException` rollback txn
  commit txn
  pure result

txQuery :: SQL -> Array PGValue -> Transaction -> IO QueryResult
txQuery sql params txn = IO (runEffectFn3 PG.txQueryBlockingImpl txn sql params)

txQuerySimple :: SQL -> Transaction -> IO QueryResult
txQuerySimple sql = txQuery sql []

txExecute :: SQL -> Array PGValue -> Transaction -> IO Int
txExecute sql params txn = txQuery sql params txn <#> _.count

end :: Connection -> IO Unit
end conn = IO (runEffectFn1 PG.endBlockingImpl conn)

-- | Calls the handler with every notification on the channel, on a goroutine that listens for
-- | them, until `unlisten`.
listen :: Channel -> (Notification -> IO Unit) -> Connection -> IO Unit
listen channel handler conn = IO (runEffectFn3 PG.listenBlockingImpl conn channel (handler >>> un IO))

unlisten :: Channel -> Connection -> IO Unit
unlisten channel conn = IO (runEffectFn2 PG.unlistenBlockingImpl conn channel)

notify :: Channel -> String -> Connection -> IO Unit
notify channel payload conn = IO (runEffectFn3 PG.notifyBlockingImpl conn channel payload)

prepare :: StatementName -> SQL -> Connection -> IO Unit
prepare name sql conn = IO (runEffectFn3 PG.prepareBlockingImpl conn name sql)

executePrepared :: StatementName -> Array PGValue -> Connection -> IO QueryResult
executePrepared name params conn = IO (runEffectFn3 PG.executePreparedBlockingImpl conn name params)

deallocate :: StatementName -> Connection -> IO Unit
deallocate name conn = IO (runEffectFn2 PG.deallocateBlockingImpl conn name)

ping :: Connection -> IO Boolean
ping conn = IO (runEffectFn1 PG.pingBlockingImpl conn)
