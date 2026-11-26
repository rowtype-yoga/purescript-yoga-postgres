# yoga-postgres

Type-safe PureScript bindings for PostgreSQL with typed query support. On JavaScript it runs on
[postgres.js](https://github.com/porsager/postgres), on Go on [pgx](https://github.com/jackc/pgx).

## Installation

```bash
spago install yoga-postgres yoga-sql-types
bun add postgres uuid
```

## Usage

```purescript
module Main where

import Prelude

import Data.Either (Either)
import Effect (Effect)
import Effect.Aff (launchAff_)
import Effect.Class (liftEffect)
import Effect.Class.Console (logShow)
import Yoga.Postgres as PG
import Yoga.Postgres.TypedQuery (executeSql)
import Yoga.SQL.PostgresTypes (SQLQuery, int, sql, (^))

type Fruit = { name :: String, stock :: Int }

lowOn :: SQLQuery (below :: Int)
lowOn = sql $ "SELECT name, stock FROM fruit WHERE stock < " ^ int @"below" ^ " ORDER BY name"

main :: Effect Unit
main = launchAff_ do
  conn <- PG.postgres { connection: PG.ConnectionString "postgres://postgres:postgres@localhost:5434/test_playground" } # liftEffect
  low <- executeSql @_ @Fruit lowOn { below: 5 } conn
  logShow (low :: Either String (Array Fruit))
  PG.end conn
```

```
(Right [{ name: "apple", stock: 3 },{ name: "quince", stock: 0 }])
```

Raw SQL is `PG.query (PG.SQL "SELECT ...") [ PG.toPGValue 42 ] conn`, transactions are
`PG.withTransaction`, and `Yoga.Postgres.Schema` builds whole queries and tables from types.

See [yoga-postgres-om](https://github.com/rowtype-yoga/purescript-yoga-postgres-om) for Om-wrapped
operations.

## On Go

The program above runs on Go as it is, with [googoo](https://github.com/i-am-the-slime/iris-go-backend).
Point your `spago.yaml` at the [Go package set](https://github.com/rowtype-yoga/purescript-go-package-sets)
and `googoo run` gives you the same output, from one Go binary that talks to Postgres with
pgx. Rows look the same as on JavaScript: `int` and `float8` are numbers, `bigint` and `numeric`
are strings, `json` is JSON, dates are dates.

On Go you usually want `IO` instead of `Aff` though: a goroutine per query, all of them in
parallel, no event loop in between. That's `yoga-postgres-io`, which is in the package set too:

```yaml
package:
  name: shop
  dependencies:
    - console
    - effect
    - either
    - go-io
    - prelude
    - yoga-postgres
    - yoga-postgres-io
    - yoga-sql-types
workspace:
  packageSet:
    url: https://raw.githubusercontent.com/rowtype-yoga/purescript-go-package-sets/go-0.1.18-20261126.5/packages.json
```

```purescript
module Main where

import Prelude

import Data.Either (Either)
import Effect (Effect)
import Go.IO (launchIO_)
import Go.IO.Async (forConcurrently)
import Go.IO.Console (logShow)
import Yoga.Postgres as PG
import Yoga.Postgres.IO as PGIO
import Yoga.Postgres.TypedQuery.IO (executeSql)
import Yoga.SQL.PostgresTypes (SQLQuery, int, sql, (^))

type Fruit = { name :: String, stock :: Int }

lowOn :: SQLQuery (below :: Int)
lowOn = sql $ "SELECT name, stock FROM fruit WHERE stock < " ^ int @"below" ^ " ORDER BY name"

main :: Effect Unit
main = launchIO_ do
  conn <- PGIO.postgres { connection: PG.ConnectionString "postgres://postgres:postgres@localhost:5434/test_playground" }
  _ <- PGIO.executeSimple (PG.SQL "CREATE TABLE IF NOT EXISTS fruit (name TEXT PRIMARY KEY, stock INT NOT NULL)") conn
  _ <- PGIO.execute (PG.SQL "INSERT INTO fruit VALUES ($1, 3), ($2, 12), ($3, 0) ON CONFLICT DO NOTHING") (PG.params [ "apple", "pear", "quince" ]) conn
  answers <- forConcurrently [ 1, 5, 20 ] \below -> executeSql @_ @Fruit lowOn { below } conn
  logShow (answers :: Array (Either String (Array Fruit)))
  PGIO.end conn
```

```
$ googoo run
[(Right [{ name: "quince", stock: 0 }]),(Right [{ name: "apple", stock: 3 },{ name: "quince", stock: 0 }]),(Right [{ name: "apple", stock: 3 },{ name: "pear", stock: 12 },{ name: "quince", stock: 0 }])]
```

The three queries ran at the same time, on three connections of the pool. `Yoga.Postgres.IO`
has everything `Yoga.Postgres` has (`query`, `execute`, `withTransaction`, `listen`, ...), with
`IO` where the other one has `Aff`. `Yoga.Postgres.TypedQuery.IO` runs yoga-sql-types queries and
`Yoga.Postgres.Schema.IO` runs `Schema` ones. You need googoo 0.1.18-go.5 or newer and Go 1.27.

A few things are different on Go:

- an `Int` is 64 bits, so check what you send into an `integer` column;
- `timestamp` without a time zone is read as UTC, postgres.js reads it in the local zone;
- `onparameter` reports the parameters Postgres announces, at connect and after each statement;
- `Data.UUID.genUUID` has no Go version yet, `SELECT gen_random_uuid()` does the job.

## Tests

Start Postgres with `docker compose -f docker-compose.test.yml up -d --wait`, then

```bash
spago test -p yoga-postgres                                  # JavaScript
googoo run -p yoga-postgres --main Test.Postgres.GoMain      # Go
googoo run -p yoga-postgres-io --main Test.Postgres.IO.Main  # Go, the IO version
```

## License

MIT
