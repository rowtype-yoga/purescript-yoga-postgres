module Yoga.Postgres where

import Prelude

import Data.DateTime (DateTime)
import Data.DateTime.Instant (fromDateTime, instant, toDateTime, unInstant)
import Data.Either (Either(..))
import Data.Maybe (Maybe)
import Data.Newtype (class Newtype)
import Data.Nullable (Nullable)
import Data.Nullable as Nullable
import Data.Time.Duration (Milliseconds(..))
import Data.UUID (UUID)
import Data.UUID as UUID
import Effect (Effect)
import Effect.Aff (Aff, generalBracket, makeAff, nonCanceler)
import Effect.Exception (Error)
import Effect.Uncurried (EffectFn1, EffectFn2, EffectFn3, EffectFn4, EffectFn5, mkEffectFn1, runEffectFn1, runEffectFn3, runEffectFn4, runEffectFn5)
import Foreign (Foreign)
import Prim.Row (class Union)

-- Opaque Postgres types
foreign import data Connection :: Type
foreign import data Transaction :: Type
foreign import data PGValue :: Type

-- Newtypes for type safety

-- Connection configuration
newtype PostgresHost = PostgresHost String

derive instance Newtype PostgresHost _
derive newtype instance Eq PostgresHost
derive newtype instance Show PostgresHost

newtype PostgresPort = PostgresPort Int

derive instance Newtype PostgresPort _
derive newtype instance Eq PostgresPort
derive newtype instance Show PostgresPort

newtype PostgresDatabase = PostgresDatabase String

derive instance Newtype PostgresDatabase _
derive newtype instance Eq PostgresDatabase
derive newtype instance Show PostgresDatabase

newtype PostgresUsername = PostgresUsername String

derive instance Newtype PostgresUsername _
derive newtype instance Eq PostgresUsername
derive newtype instance Show PostgresUsername

newtype PostgresPassword = PostgresPassword String

derive instance Newtype PostgresPassword _
derive newtype instance Eq PostgresPassword
derive newtype instance Show PostgresPassword

newtype ConnectionString = ConnectionString String

derive instance Newtype ConnectionString _
derive newtype instance Eq ConnectionString
derive newtype instance Show ConnectionString

newtype MaxConnections = MaxConnections Int

derive instance Newtype MaxConnections _
derive newtype instance Eq MaxConnections
derive newtype instance Ord MaxConnections
derive newtype instance Show MaxConnections

newtype IdleTimeout = IdleTimeout Milliseconds

derive instance Newtype IdleTimeout _
derive newtype instance Eq IdleTimeout
derive newtype instance Ord IdleTimeout
derive newtype instance Show IdleTimeout

newtype ConnectTimeout = ConnectTimeout Milliseconds

derive instance Newtype ConnectTimeout _
derive newtype instance Eq ConnectTimeout
derive newtype instance Ord ConnectTimeout
derive newtype instance Show ConnectTimeout

newtype StatementTimeout = StatementTimeout Milliseconds

derive instance Newtype StatementTimeout _
derive newtype instance Eq StatementTimeout
derive newtype instance Ord StatementTimeout
derive newtype instance Show StatementTimeout

-- Query types
newtype SQL = SQL String

derive instance Newtype SQL _
derive newtype instance Eq SQL
derive newtype instance Show SQL

-- Type-safe SQL parameters
class ToPGValue a where
  toPGValue :: a -> PGValue

instance ToPGValue String where
  toPGValue = unsafePGValue

instance ToPGValue Int where
  toPGValue = unsafePGValue

instance ToPGValue Number where
  toPGValue = unsafePGValue

instance ToPGValue Boolean where
  toPGValue = unsafePGValue

instance ToPGValue a => ToPGValue (Array a) where
  toPGValue arr = unsafePGValue (map toPGValue arr)

instance ToPGValue UUID where
  toPGValue = toPGValue <<< UUID.toString

instance ToPGValue Foreign where
  toPGValue = unsafePGValue

-- | Any value as a parameter, as it is. The instances above say which values Postgres takes.
foreign import unsafePGValue :: forall a. a -> PGValue

-- Type-safe parameter builder (just use Array - already has Semigroup/Monoid)
param :: forall a. ToPGValue a => a -> Array PGValue
param x = [ toPGValue x ]

params :: forall a. ToPGValue a => Array a -> Array PGValue
params xs = map toPGValue xs

-- Result types
type Row = Foreign

type QueryResult =
  { rows :: Array Row
  , count :: Int
  , command :: String
  }

-- Create Postgres connection
type PostgresConfigImpl =
  ( host :: PostgresHost
  , port :: PostgresPort
  , database :: PostgresDatabase
  , username :: PostgresUsername
  , password :: PostgresPassword
  , connection :: ConnectionString
  , max :: MaxConnections
  , idle_timeout :: IdleTimeout
  , connect_timeout :: ConnectTimeout
  , ssl :: Boolean
  , debug :: Boolean
  , onnotice :: Effect Unit
  , onparameter :: Foreign -> Effect Unit
  )

foreign import postgresImpl :: forall opts. EffectFn1 { | opts } Connection

postgres :: forall opts opts_. Union opts opts_ PostgresConfigImpl => { | opts } -> Effect Connection
postgres opts = runEffectFn1 postgresImpl opts

-- Query operations

-- Execute query with parameters
query :: SQL -> Array PGValue -> Connection -> Aff QueryResult
query sql ps conn = fromCallbacks (runEffectFn5 queryImpl conn sql ps)

foreign import queryImpl :: EffectFn5 Connection SQL (Array PGValue) (EffectFn1 Error Unit) (EffectFn1 QueryResult Unit) Unit

-- Execute simple query (no parameters)
querySimple :: SQL -> Connection -> Aff QueryResult
querySimple sql conn = fromCallbacks (runEffectFn4 querySimpleImpl conn sql)

foreign import querySimpleImpl :: EffectFn4 Connection SQL (EffectFn1 Error Unit) (EffectFn1 QueryResult Unit) Unit

-- Query one row with parameters (returns Maybe)
queryOne :: SQL -> Array PGValue -> Connection -> Aff (Maybe Row)
queryOne sql ps conn = fromCallbacks (runEffectFn5 queryOneImpl conn sql ps) <#> Nullable.toMaybe

foreign import queryOneImpl :: EffectFn5 Connection SQL (Array PGValue) (EffectFn1 Error Unit) (EffectFn1 (Nullable Row) Unit) Unit

-- Query one row simple (no parameters, returns Maybe)
queryOneSimple :: SQL -> Connection -> Aff (Maybe Row)
queryOneSimple sql conn = fromCallbacks (runEffectFn4 queryOneSimpleImpl conn sql) <#> Nullable.toMaybe

foreign import queryOneSimpleImpl :: EffectFn4 Connection SQL (EffectFn1 Error Unit) (EffectFn1 (Nullable Row) Unit) Unit

-- Unsafe operations that return exact row or throw
unsafe :: SQL -> Array PGValue -> Connection -> Aff Row
unsafe sql ps conn = fromCallbacks (runEffectFn5 unsafeImpl conn sql ps)

foreign import unsafeImpl :: EffectFn5 Connection SQL (Array PGValue) (EffectFn1 Error Unit) (EffectFn1 Row Unit) Unit

-- Execute query (for INSERT/UPDATE/DELETE without caring about results)
execute :: SQL -> Array PGValue -> Connection -> Aff Int
execute sql ps conn = fromCallbacks (runEffectFn5 executeImpl conn sql ps)

foreign import executeImpl :: EffectFn5 Connection SQL (Array PGValue) (EffectFn1 Error Unit) (EffectFn1 Int Unit) Unit

-- Execute simple (no parameters)
executeSimple :: SQL -> Connection -> Aff Int
executeSimple sql conn = fromCallbacks (runEffectFn4 executeSimpleImpl conn sql)

foreign import executeSimpleImpl :: EffectFn4 Connection SQL (EffectFn1 Error Unit) (EffectFn1 Int Unit) Unit

-- Transaction operations

-- Begin transaction
begin :: Connection -> Aff Transaction
begin conn = fromCallbacks (runEffectFn3 beginImpl conn)

foreign import beginImpl :: EffectFn3 Connection (EffectFn1 Error Unit) (EffectFn1 Transaction Unit) Unit

-- Commit transaction
commit :: Transaction -> Aff Unit
commit txn = fromCallbacks (runEffectFn3 commitImpl txn)

foreign import commitImpl :: EffectFn3 Transaction (EffectFn1 Error Unit) (EffectFn1 Unit Unit) Unit

-- Rollback transaction
rollback :: Transaction -> Aff Unit
rollback txn = fromCallbacks (runEffectFn3 rollbackImpl txn)

foreign import rollbackImpl :: EffectFn3 Transaction (EffectFn1 Error Unit) (EffectFn1 Unit Unit) Unit

-- Low-level escape hatch for code that needs the raw transaction handle.
withTransaction :: forall a. (Transaction -> Aff a) -> Connection -> Aff a
withTransaction operation conn =
  generalBracket (begin conn)
    { killed: \_ -> rollback
    , failed: \_ -> rollback
    , completed: \_ -> commit
    }
    operation

-- Query within transaction
txQuery :: SQL -> Array PGValue -> Transaction -> Aff QueryResult
txQuery sql ps txn = fromCallbacks (runEffectFn5 txQueryImpl txn sql ps)

foreign import txQueryImpl :: EffectFn5 Transaction SQL (Array PGValue) (EffectFn1 Error Unit) (EffectFn1 QueryResult Unit) Unit

txQuerySimple :: SQL -> Transaction -> Aff QueryResult
txQuerySimple sql txn = fromCallbacks (runEffectFn4 txQuerySimpleImpl txn sql)

foreign import txQuerySimpleImpl :: EffectFn4 Transaction SQL (EffectFn1 Error Unit) (EffectFn1 QueryResult Unit) Unit

txExecute :: SQL -> Array PGValue -> Transaction -> Aff Int
txExecute sql ps txn = fromCallbacks (runEffectFn5 txExecuteImpl txn sql ps)

foreign import txExecuteImpl :: EffectFn5 Transaction SQL (Array PGValue) (EffectFn1 Error Unit) (EffectFn1 Int Unit) Unit

-- | The transaction as a Connection: every statement run on it runs in the transaction.
foreign import txToConnection :: Transaction -> Connection

-- | Whether the Connection is a transaction's, from `txToConnection`.
foreign import isTransactionConnection :: Connection -> Boolean

-- Connection management

-- End connection/pool
end :: Connection -> Aff Unit
end conn = fromCallbacks (runEffectFn3 endImpl conn)

foreign import endImpl :: EffectFn3 Connection (EffectFn1 Error Unit) (EffectFn1 Unit Unit) Unit

-- Listen for notifications (LISTEN/NOTIFY)
newtype Channel = Channel String

derive instance Newtype Channel _
derive newtype instance Eq Channel
derive newtype instance Show Channel

type Notification =
  { channel :: Channel
  , payload :: String
  }

listen :: Channel -> (Notification -> Effect Unit) -> Connection -> Aff Unit
listen channel handler conn = fromCallbacks (runEffectFn5 listenImpl conn channel handler)

foreign import listenImpl :: EffectFn5 Connection Channel (Notification -> Effect Unit) (EffectFn1 Error Unit) (EffectFn1 Unit Unit) Unit

unlisten :: Channel -> Connection -> Aff Unit
unlisten channel conn = fromCallbacks (runEffectFn4 unlistenImpl conn channel)

foreign import unlistenImpl :: EffectFn4 Connection Channel (EffectFn1 Error Unit) (EffectFn1 Unit Unit) Unit

notify :: Channel -> String -> Connection -> Aff Unit
notify channel payload conn = fromCallbacks (runEffectFn5 notifyImpl conn channel payload)

foreign import notifyImpl :: EffectFn5 Connection Channel String (EffectFn1 Error Unit) (EffectFn1 Unit Unit) Unit

-- Prepared statements
newtype StatementName = StatementName String

derive instance Newtype StatementName _
derive newtype instance Eq StatementName
derive newtype instance Show StatementName

type PreparedStatement =
  { name :: StatementName
  , query :: SQL
  }

prepare :: StatementName -> SQL -> Connection -> Aff Unit
prepare name sql conn = fromCallbacks (runEffectFn5 prepareImpl conn name sql)

foreign import prepareImpl :: EffectFn5 Connection StatementName SQL (EffectFn1 Error Unit) (EffectFn1 Unit Unit) Unit

executePrepared :: StatementName -> Array PGValue -> Connection -> Aff QueryResult
executePrepared name ps conn = fromCallbacks (runEffectFn5 executePreparedImpl conn name ps)

foreign import executePreparedImpl :: EffectFn5 Connection StatementName (Array PGValue) (EffectFn1 Error Unit) (EffectFn1 QueryResult Unit) Unit

deallocate :: StatementName -> Connection -> Aff Unit
deallocate name conn = fromCallbacks (runEffectFn4 deallocateImpl conn name)

foreign import deallocateImpl :: EffectFn4 Connection StatementName (EffectFn1 Error Unit) (EffectFn1 Unit Unit) Unit

-- Utility functions

-- Check connection health
ping :: Connection -> Aff Boolean
ping conn = fromCallbacks (runEffectFn3 pingImpl conn)

foreign import pingImpl :: EffectFn3 Connection (EffectFn1 Error Unit) (EffectFn1 Boolean Unit) Unit

-- Get connection options
type ConnectionOptions = { host :: String, port :: Int, database :: String }

options :: Connection -> Effect ConnectionOptions
options = runEffectFn1 optionsImpl

foreign import optionsImpl :: EffectFn1 Connection ConnectionOptions

-- | Runs a foreign operation that answers through exactly one of its two callbacks: the error
-- | one or the result one. Every asynchronous foreign import here has that shape, so the same
-- | PureScript runs on JavaScript, where the callbacks follow a promise, and on Go, where they
-- | follow a goroutine.
fromCallbacks :: forall a. (EffectFn1 Error Unit -> EffectFn1 a Unit -> Effect Unit) -> Aff a
fromCallbacks start = makeAff \done -> start (mkEffectFn1 (done <<< Left)) (mkEffectFn1 (done <<< Right)) $> nonCanceler

-- Dates and timestamps

-- | A `date`, `timestamp` or `timestamptz` value from a row, as a `DateTime`.
readDateTime :: Foreign -> Maybe DateTime
readDateTime value = Nullable.toMaybe (instantMillisImpl value) >>= (Milliseconds >>> instant) <#> toDateTime

-- | The milliseconds since the epoch of a row's date or timestamp: a `Date` on JavaScript, a
-- | `time.Time` on Go.
foreign import instantMillisImpl :: Foreign -> Nullable Number

-- | A `DateTime` as a parameter for a `date`, `timestamp` or `timestamptz`.
dateTimeToPGValue :: DateTime -> PGValue
dateTimeToPGValue dateTime = pgTimestampImpl (unwrapMilliseconds (unInstant (fromDateTime dateTime)))
  where
  unwrapMilliseconds (Milliseconds millis) = millis

foreign import pgTimestampImpl :: Number -> PGValue

-- Go only: the same operations, blocking the goroutine that runs them. yoga-postgres-io wraps
-- them in `IO`. On JavaScript nothing can block, so they throw.

foreign import queryBlockingImpl :: EffectFn3 Connection SQL (Array PGValue) QueryResult
foreign import txQueryBlockingImpl :: EffectFn3 Transaction SQL (Array PGValue) QueryResult
foreign import beginBlockingImpl :: EffectFn1 Connection Transaction
foreign import commitBlockingImpl :: EffectFn1 Transaction Unit
foreign import rollbackBlockingImpl :: EffectFn1 Transaction Unit
foreign import endBlockingImpl :: EffectFn1 Connection Unit
foreign import listenBlockingImpl :: EffectFn3 Connection Channel (Notification -> Effect Unit) Unit
foreign import unlistenBlockingImpl :: EffectFn2 Connection Channel Unit
foreign import notifyBlockingImpl :: EffectFn3 Connection Channel String Unit
foreign import prepareBlockingImpl :: EffectFn3 Connection StatementName SQL Unit
foreign import executePreparedBlockingImpl :: EffectFn3 Connection StatementName (Array PGValue) QueryResult
foreign import deallocateBlockingImpl :: EffectFn2 Connection StatementName Unit
foreign import pingBlockingImpl :: EffectFn1 Connection Boolean
