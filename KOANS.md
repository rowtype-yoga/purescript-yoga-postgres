# PostgreSQL Koans

Small “will this compile?” puzzles from the typed query builder. Each prompt is short enough to adapt into a post; keep the answer for a follow-up.

## Koan 1 — GROUP BY

### Prompt

PureScript knows both the table schema and selected columns. Should this compile?

```purescript
from users
  # select @"name, email"
  # groupBy @"name"
```

The inferred result row is:

```purescript
(name :: String, email :: String)
```

PostgreSQL koan: which column betrays us only at runtime?

### Answer

It currently compiles and renders:

```sql
SELECT name, email FROM users GROUP BY name
```

PostgreSQL rejects `email`: every selected, non-aggregated expression must participate in the grouping. The type-level parser validates column existence but does not yet relate the SELECT expressions to GROUP BY.

## Koan 2 — Nothing to insert

### Prompt

Every column has a database-generated value:

```purescript
type Config = Table "config"
  ( id :: Int # PrimaryKey # AutoIncrement
  , active :: Boolean # Default True
  , score :: Int # Default 0
  )

from (Proxy :: Proxy Config) # insert {}
```

The empty record is exactly the right input. What SQL should it produce?

### Answer

PostgreSQL expects:

```sql
INSERT INTO config DEFAULT VALUES
```

The builder currently emits invalid SQL:

```sql
INSERT INTO config () VALUES ()
```

The input type is correct; the zero-column rendering branch is not.

## Koan 3 — One means how many?

### Prompt

What should `executeSqlOne` return when a query unexpectedly produces two rows?

```purescript
executeSqlOne query params connection
  :: Aff (Either String (Maybe User))
```

Choose one:

1. `Left "expected at most one row"`
2. `Right (Just firstRow)`
3. `Right Nothing`

### Answer

Today it returns `Right Nothing`. The implementation maps both zero rows and multiple rows to `Nothing`, so “not found” and “cardinality bug” are indistinguishable. A one-row API should preserve that invariant in its result or error channel.

## Koan 4 — Half a second

### Prompt

PostgreSQL returns this `TIME` value:

```text
14:30:00.5
```

How many milliseconds does the PureScript decoder put in `PGTime`?

### Answer

Today: `5`. Correct: `500`.

The decoder parses the fractional digits directly as milliseconds. PostgreSQL fractions are decimal fractions of a second, so `.5`, `.50`, and `.500` must all decode to 500 milliseconds; longer fractions also need an explicit rounding or truncation rule.
