module Test.Postgres.IO.Main where

import Prelude

import Data.Array as Array
import Data.Either (Either(..), isLeft)
import Data.Maybe (Maybe(..))
import Data.Time.Duration (Milliseconds(..))
import Effect (Effect)
import Effect.Aff (Aff, launchAff_)
import Effect.Exception (error)
import Go.IO (IO, threadDelay, throwIO, toAff, try)
import Go.IO.Async (mapConcurrently)
import Go.IO.IORef (modifyIORef, newIORef, readIORef)
import Test.Spec (Spec, describe, it)
import Test.Spec.Assertions (shouldEqual, shouldSatisfy)
import Test.Spec.Reporter.Console (consoleReporter)
import Test.Spec.Runner (runSpec)
import Type.Function (type (#))
import Type.Proxy (Proxy(..))
import Yoga.JSON (class ReadForeign)
import Yoga.JSON as JSON
import Yoga.Postgres as PG
import Yoga.Postgres.IO as PGIO
import Yoga.Postgres.Schema as Schema
import Yoga.Postgres.Schema.IO as SchemaIO
import Yoga.Postgres.TypedQuery.IO as TypedIO
import Yoga.SQL.PostgresTypes (SQLQuery, int, sql, str, (^))

-- | The specs on Go, against the Postgres of ../docker-compose.test.yml, which has to be up.
main :: Effect Unit
main = launchAff_ (runSpec [ consoleReporter ] spec)

spec :: Spec Unit
spec = describe "Yoga.Postgres.IO" do
  it "queries with parameters and reads rows with yoga-json" do
    rows <- inIO $ withPets \conn -> do
      result <- PGIO.query (PG.SQL "SELECT name, legs FROM pets WHERE legs > $1 ORDER BY name") [ PG.toPGValue 2 ] conn
      readRows @{ name :: String, legs :: Int } result.rows
    rows `shouldEqual` [ { name: "Rex", legs: 4 }, { name: "Tom", legs: 4 } ]

  it "finds one row, or none" do
    found <- inIO $ withPets \conn -> do
      tweety <- PGIO.queryOne (PG.SQL "SELECT legs FROM pets WHERE name = $1") [ PG.toPGValue "Tweety" ] conn
      nobody <- PGIO.queryOne (PG.SQL "SELECT legs FROM pets WHERE name = $1") [ PG.toPGValue "Nemo" ] conn
      pure { tweety: tweety <#> JSON.read, nobody: nobody <#> const unit }
    found.tweety `shouldEqual` Just (Right { legs: 2 })
    found.nobody `shouldEqual` Nothing

  it "throws from unsafe when no row comes back" do
    outcome <- inIO $ withPets \conn -> try (PGIO.unsafe (PG.SQL "SELECT 1 WHERE false") [] conn)
    (outcome <#> const unit) `shouldSatisfy` isLeft

  it "counts the rows a statement changed" do
    changed <- inIO $ withPets \conn -> PGIO.execute (PG.SQL "UPDATE pets SET legs = legs + $1 WHERE legs = 4") [ PG.toPGValue 1 ] conn
    changed `shouldEqual` 2

  it "commits a transaction that returns and rolls back one that throws" do
    names <- inIO $ withPets \conn -> do
      PGIO.withTransaction (\txn -> PGIO.txExecute (PG.SQL "INSERT INTO pets (name, legs) VALUES ($1, $2)") [ PG.toPGValue "Nemo", PG.toPGValue 0 ] txn) conn # void
      _ <- try $ PGIO.withTransaction
        ( \txn -> do
            _ <- PGIO.txExecute (PG.SQL "INSERT INTO pets (name, legs) VALUES ($1, $2)") [ PG.toPGValue "Ghost", PG.toPGValue 0 ] txn
            throwIO (error "changed my mind")
        )
        conn
      result <- PGIO.querySimple (PG.SQL "SELECT name FROM pets WHERE legs = 0") conn
      readRows @{ name :: String } result.rows
    names `shouldEqual` [ { name: "Nemo" } ]

  it "runs yoga-sql-types queries with their parameters from a record" do
    found <- inIO $ withPets \conn -> TypedIO.executeSql @_ @{ name :: String } leggedPets { legs: 4, prefix: "R%" } conn
    found `shouldEqual` Right [ { name: "Rex" } ]

  it "runs yoga-sql-types mutations" do
    inserted <- inIO $ withPets \conn -> TypedIO.executeMutation newPet { name: "Polly", legs: 2 } conn
    inserted `shouldEqual` 1

  it "runs Schema queries" do
    found <- inIO $ withPets \conn ->
      Schema.from petsTable
        # Schema.select @"name"
        # Schema.where_ @"legs = $legs"
        # Schema.orderBy @"name"
        # SchemaIO.runQuery conn { legs: 4 }
    found `shouldEqual` [ { name: "Rex" }, { name: "Tom" } ]

  it "runs queries on many goroutines at once" do
    counts <- inIO $ withPets \conn ->
      Array.range 1 16 # mapConcurrently \n ->
        PGIO.execute (PG.SQL "INSERT INTO pets (name, legs) VALUES ($1, $2)") [ PG.toPGValue ("pet " <> show n), PG.toPGValue n ] conn
    counts `shouldEqual` Array.replicate 16 1

  it "hands notifications to the handler until unlisten" do
    payloads <- inIO $ withPets \conn -> do
      received <- newIORef []
      let channel = PG.Channel "pets_io"
      PGIO.listen channel (\notification -> modifyIORef received (_ <> [ notification.payload ])) conn
      PGIO.notify channel "woof" conn
      threadDelay (Milliseconds 100.0)
      PGIO.unlisten channel conn
      PGIO.notify channel "meow" conn
      threadDelay (Milliseconds 100.0)
      readIORef received
    payloads `shouldEqual` [ "woof" ]

  it "runs prepared statements by name" do
    count <- inIO $ withPets \conn -> do
      let name = PG.StatementName "count_legs"
      PGIO.prepare name (PG.SQL "SELECT name FROM pets WHERE legs = $1") conn
      result <- PGIO.executePrepared name [ PG.toPGValue 4 ] conn
      PGIO.deallocate name conn
      pure result.count
    count `shouldEqual` 2

  it "answers ping until the pool ends" do
    answers <- inIO do
      conn <- testConnection
      before <- PGIO.ping conn
      PGIO.end conn
      after <- PGIO.ping conn
      pure [ before, after ]
    answers `shouldEqual` [ true, false ]

type PetsTable = Schema.Table "pets"
  ( id :: Int # Schema.PrimaryKey # Schema.AutoIncrement
  , name :: String
  , legs :: Int
  )

petsTable :: Proxy PetsTable
petsTable = Proxy

leggedPets :: SQLQuery (legs :: Int, prefix :: String)
leggedPets = sql $ "SELECT name FROM pets WHERE legs = " ^ int @"legs" ^ " AND name LIKE " ^ str @"prefix"

newPet :: SQLQuery (name :: String, legs :: Int)
newPet = sql $ "INSERT INTO pets (name, legs) VALUES (" ^ str @"name" ^ ", " ^ int @"legs" ^ ")"

inIO :: forall a. IO a -> Aff a
inIO = toAff

testConnection :: IO PG.Connection
testConnection = PGIO.postgres
  { host: PG.PostgresHost "localhost"
  , port: PG.PostgresPort 5434
  , database: PG.PostgresDatabase "test_playground"
  , username: PG.PostgresUsername "postgres"
  , password: PG.PostgresPassword "postgres"
  }

-- | A fresh pets table with Rex, Tom and Tweety, for the action.
withPets :: forall a. (PG.Connection -> IO a) -> IO a
withPets action = do
  conn <- testConnection
  _ <- PGIO.executeSimple (PG.SQL "DROP TABLE IF EXISTS pets") conn
  _ <- PGIO.executeSimple (PG.SQL (Schema.createTableDDL @PetsTable)) conn
  _ <- PGIO.execute (PG.SQL "INSERT INTO pets (name, legs) VALUES ($1, 4), ($2, 4), ($3, 2)") (PG.params [ "Rex", "Tom", "Tweety" ]) conn
  result <- action conn
  PGIO.end conn
  pure result

readRows :: forall @row. ReadForeign row => Array PG.Row -> IO (Array row)
readRows rows = case Schema.decodeRows rows of
  Left errs -> throwIO (error (show errs))
  Right decoded -> pure decoded
