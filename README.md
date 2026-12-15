# Poseidon

Poseidon runs the SQL you write against PostgreSQL and maps the rows to your
own Haskell types. It is not an ORM: no query builder, no schema in Haskell,
no magic. You write SQL, Poseidon sends it safely, decodes the result
strictly, and keeps the connections healthy.

```haskell
{-# LANGUAGE DeriveAnyClass, DeriveGeneric, OverloadedStrings #-}

import Data.Int (Int64)
import Data.Text (Text)
import Database.Poseidon

data User = User {id :: Int64, name :: Text, email :: Maybe Text}
  deriving stock (Generic, Show)
  deriving anyclass FromRow

main :: IO ()
main = withDatabase (defaultSettings "postgresql://localhost/app") $ \db -> do
  users <- fetchAll db "SELECT id, name, email FROM users WHERE name ILIKE $1" (Only ("a%" :: Text))
  mapM_ print (users :: [User])

  runTransaction db $ \conn -> do
    _ <- execute conn "UPDATE users SET email = NULL WHERE id = $1" (Only (42 :: Int64))
    _ <- execute_ conn "INSERT INTO audit (event) VALUES ('cleanup')"
    pure ()
```

## What you get

- **Correct decoding.** Values arrive in PostgreSQL's binary format with the
  OID of their type, and each decoder checks it: an `int4` is never read as
  text, a `numeric` never silently loses precision, a `NULL` is only accepted
  by `Maybe`. Mismatches are errors that name the column, both types and the
  statement.
- **Strict row mapping.** A record maps its fields to the columns of the same
  name, in any order. A missing column, a column left over or two columns of
  the same name are reported before any row is decoded.
- **Safe parameters.** Parameters (`$1`, `$2`...) are always sent apart from
  the SQL text, typed where it matters.
- **A pool that heals.** Connections are checked before use when they have
  been idle, recycled after a maximum lifetime, closed when broken, and the
  pool is purged after the server restarts or fails over.
- **Retries that are safe.** A statement is retried only when it certainly
  did not run (the connection was lost before sending it) or when PostgreSQL
  asks for it (serialization failure, deadlock). A transaction is retried as a
  whole. A `COMMIT` whose outcome is unknown is never retried and raises
  `TransactionOutcomeUnknown`.
- **Interruptible queries.** `timeout`, `cancel` or any async exception
  cancels the running statement on the server and leaves the connection
  usable.
- **Fast paths.** `executeMany` pipelines its statements, `foldRows`
  streams huge results row by row in constant memory, `copyIn` loads data with
  `COPY FROM STDIN`.
- **Extensible.** Map your own PostgreSQL types (enums, domains, extension
  types) with a few lines, without touching the library. See
  [poseidon-postgis](https://github.com/FlogFr/poseidon-postgis) for PostGIS
  geometries.

## Requirements

- GHC 9.6 to 9.12.
- libpq 14 or later (the PostgreSQL client library) and its headers:
  `libpq-dev` on Debian/Ubuntu, `postgresql-libs` on Arch, `libpq` with
  Homebrew.
- PostgreSQL: tested on 15 to 18.

## Connecting

```haskell
db <- newDatabase (defaultSettings "postgresql://app@db.internal/app")
  { poolSize = 20
  , statementTimeout = Just 30                      -- seconds
  , sessionParameters = [("search_path", "app"), ("lock_timeout", "5s")]
  , onEvent = \event -> logDebug (show event)        -- logs and metrics
  }
```

| Setting | Default | |
|---|---|---|
| `connectionString` | | `IO Text`, run for each new connection: it may fetch a short-lived password. `PG*` variables and `~/.pgpass` apply. |
| `connectTimeout` | 10 s | |
| `applicationName` | `poseidon` | Unless the connection string or `PGAPPNAME` sets one. |
| `statementTimeout` | none | |
| `sessionParameters` | `[]` | Applied in one round trip when a connection opens. |
| `afterConnect` | nothing | Run on each new connection. |
| `poolSize` | 10 | |
| `acquireTimeout` | 30 s | Then `PoolTimeout`. |
| `idleTimeout` | 5 min | |
| `maxLifetime` | 1 h | Picks up a new server after a failover or a DNS change. |
| `healthCheckAfter` | 5 s | Ping a connection idle for this long before handing it out. |
| `retryPolicy` | 3 attempts | Exponential backoff with full jitter; `noRetry` disables. |

`withDatabase` closes the pool at the end. For one connection without a pool,
use `connect` and `close`: statements, `transaction` and `rollbackAfter` take a
`Database` (a connection of the pool for the duration of the call) or a
`Connection`.

## Running statements

```haskell
n     <- execute db "UPDATE users SET active = false WHERE last_seen < $1" (Only cutoff)
users <- fetchAll db "SELECT id, name, email FROM users" ()           :: IO [User]
user  <- fetchOne db "SELECT id, name, email FROM users WHERE id = $1" (Only uid)
mUser <- fetchOptional db "SELECT ... WHERE email = $1" (Only email)  :: IO (Maybe User)
count <- fetchValue db "SELECT count(*) FROM users" ()                :: IO Int64
names <- fetchValues db "SELECT name FROM users" ()                   :: IO [Text]
```

- Parameters are a tuple (up to 10), `Only x`, `()`, a list of `Param`, or
  any record deriving `ToParams` (fields in order).
- `fetchOne` throws `NoRows` or `TooManyRows`; `fetchOptional` throws
  `TooManyRows`.
- `executeMany` runs a statement for each set of parameters, atomically and
  pipelined:

  ```haskell
  executeMany db "INSERT INTO tags (post_id, tag) VALUES ($1, $2)" [(post, t) | t <- tags]
  ```

- `foldRows` and `forEachRow` stream the rows (single-row mode):

  ```haskell
  total <- foldRows db "SELECT amount FROM payments" () 0 $ \acc (Only amount) ->
    pure $! acc + (amount :: Scientific)
  ```

- `copyIn` sends data with `COPY ... FROM STDIN`:

  ```haskell
  copyIn db "COPY points (x, y) FROM STDIN (FORMAT csv)" $ \send ->
    mapM_ send ["1,2\n", "3,4\n"]
  ```

### Type mapping

| PostgreSQL | Haskell |
|---|---|
| `boolean` | `Bool` |
| `smallint`, `integer`, `bigint` | `Int64`, `Int`, `Integer`; `Int32` up to `integer`; `Int16` for `smallint` |
| `numeric` | `Scientific`, `Integer` (integral values) |
| `real`, `double precision` | `Double`; `Float` for `real` |
| `text`, `varchar`, `char(n)`, `name`, enums, `citext` | `Text`, lazy `Text`, `String` |
| `"char"` | `Char` |
| `bytea` | `ByteString`, lazy `ByteString` |
| `uuid` | `UUID` |
| `date`, `time`, `timestamp`, `timestamptz` | `Day`, `TimeOfDay`, `LocalTime`, `UTCTime`, `ZonedTime` |
| `interval` | `CalendarDiffTime` |
| `json`, `jsonb` | `Aeson.Value`, `Json a` (any `FromJSON`/`ToJSON`) |
| one-dimensional arrays | `PGArray a`, `Vector a` |
| nullable anything | `Maybe a` |
| anything | `RawValue` (OID and raw bytes) |

`Text` parameters are sent with an unspecified type, so the server infers it
from the statement: the same `Text` fits a `text`, `varchar`, enum, `json` or
`citext` column. Where the statement does not tell the type, add a cast:
`$1::text`. The same holds for `NULL` (`Nothing`), which libpq cannot send
typed: write `$1::text IS NULL`, not `$1 IS NULL`.

### Your own types

```haskell
-- A refinement of an existing type
newtype Email = Email Text
instance FromField Email where fieldDecoder = refineField parseEmail fieldDecoder
instance ToField Email where toField (Email e) = toField e

-- An enum: CREATE TYPE mood AS ENUM ('happy', 'sad')
data Mood = Happy | Sad
instance FromField Mood where
  fieldDecoder = enumField $ \case
    "happy" -> Just Happy
    "sad" -> Just Sad
    _ -> Nothing
instance ToField Mood where
  toField = textParam . \case Happy -> "happy"; Sad -> "sad"

-- A type of an extension, from its binary format
instance FromField Geometry where fieldDecoder = userTypeField "geometry" parseEwkb
```

### Rows

Records map fields to columns by name; tuples and constructors without field
names map columns by position. With prefixed field names, say how to find the
column:

```haskell
data User = User {userId :: Int64, userName :: Text}
  deriving stock Generic

instance FromRow User where
  rowDecoder = genericRowDecoder defaultRowOptions {fieldToColumn = snakeCase . drop 4}
```

or write the decoder by hand:

```haskell
instance FromRow User where
  rowDecoder = User <$> column "id" <*> column "name"
```

## Transactions

```haskell
transfer :: Database -> Int64 -> Int64 -> Scientific -> IO ()
transfer db from to amount =
  runTransactionWith defaultTransactionMode {isolationLevel = Just Serializable} db $ \conn -> do
    _ <- execute conn "UPDATE accounts SET balance = balance - $1 WHERE id = $2" (amount, from)
    _ <- execute conn "UPDATE accounts SET balance = balance + $1 WHERE id = $2" (amount, to)
    pure ()
```

- `transaction` runs the body in a transaction: committed when it returns,
  rolled back when it throws. On the connection of a transaction, it uses a
  savepoint.
- `runTransaction` also retries the whole body on serialization failures,
  deadlocks and lost connections, per the retry policy. The body may run more
  than once: keep side effects other than SQL out of it.
- `rollbackAfter` runs the body and always rolls back (tests, dry runs).
- If the body catches an SQL error and returns normally, the transaction is
  rolled back and `UsageError` is thrown: PostgreSQL cannot commit after an
  error.

## Errors

Every exception of Poseidon is a `PoseidonException`, so
`catch (\(e :: PoseidonException) -> ...)` catches them all.

| Exception | When |
|---|---|
| `SqlError` | The server refused the statement. Has the SQLSTATE and all fields (`sqlConstraint`, `sqlTable`, `sqlDetail`...). `sqlErrorKind` classifies it: `UniqueViolation`, `ForeignKeyViolation`, `SerializationFailure`... |
| `ConnectionError` | The connection failed. `connectionErrorPhase` tells whether the statement certainly did not run (`WhileConnecting`, `BeforeExecution`) or may have (`DuringExecution`). |
| `DecodeError` | A column does not match the Haskell type. |
| `ResultError` | `NoRows`, `TooManyRows`, `NoResultSet`. |
| `TransactionOutcomeUnknown` | The connection was lost during `COMMIT`. |
| `PoolTimeout` | No connection of the pool became free in time. |
| `UsageError` | The library was misused (statement on a closed connection, commit after an error...). |

```haskell
result <- try @SqlError (execute db "INSERT INTO users (email) VALUES ($1)" (Only email))
case result of
  Left e | sqlErrorKind e == UniqueViolation -> pure EmailTaken
  Left e -> throwIO e
  Right _ -> pure Created
```

## Named queries

Keep the SQL in `.sql` files, each statement under a name:

```sql
-- name: active_users
-- Users seen since the given date.
SELECT id, name, email FROM users WHERE last_seen >= $1;
```

```haskell
import Database.Poseidon.Queries

queries <- loadQueries "sql"        -- a file, or every .sql file of a directory
users <- fetchAll db (queries ! "active_users") (Only since)
```

## Migrating from 0.1

0.2 is a rewrite. The ideas are the same (SQL in, your types out, generics)
but nearly every name changed:

| 0.1 | 0.2 |
|---|---|
| `connectdb` from postgresql-libpq | `newDatabase`/`withDatabase` (pool) or `connect` |
| `queryFromText conn sql params :: IO [User]` | `fetchAll db sql params :: IO [User]` |
| `[Maybe (Oid, ByteString, Format)]` parameters | tuples, `Only`, records deriving `ToParams` |
| `deriving Generic` (generics-eot) | `deriving anyclass FromRow` |
| `PGText`, `PGBool`, `PGInteger`... | `Only Text`, `fetchValue`, `fetchValues` |
| `PGDecimal`/`Float` for `numeric` | `Scientific` |
| `PGTimestamp` | `UTCTime` (`timestamptz`) or `LocalTime` (`timestamp`) |
| `PGJsonValue` | `Aeson.Value` or `Json a` |
| `ExceptionText`, `ExceptionPostgreSQL` | `SqlError` and the rest of the hierarchy |

Behaviour changes to know about:

- Columns are matched by name for records, and must match exactly: no
  missing and no extra columns.
- Types are checked: decoding an `integer` column into `Text` is now an
  error, and so is a `NULL` outside a `Maybe`.
- Statements without a result set (DDL, `UPDATE` without `RETURNING`) run
  with `execute`, not `fetchAll`.

## Development

```sh
cabal build all --enable-tests
POSEIDON_TEST_DSN=postgresql://postgres:postgres@localhost:5432/postgres cabal test
```

Without `POSEIDON_TEST_DSN` only the unit tests run. The integration tests
create and drop a `poseidon_tests` schema. Set `POSEIDON_TEST_REQUIRE_DB=1` to
fail instead of skipping when the database is unreachable, and
`POSEIDON_TEST_RESTART_CMD` (for instance `docker restart pg`) to run the
server-restart test.

## License

BSD-3-Clause. See [LICENSE](LICENSE).
