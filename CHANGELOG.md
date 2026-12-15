# Revision history for poseidon

## 0.2.0.0 -- unreleased

A rewrite. The library keeps its purpose (run the SQL you write, get your own
types back) on new foundations. Nearly every name changed: see "Migrating from
0.1" in the README.

### Breaking changes

* `queryFromText` and the libpq parameter lists are replaced by `execute`,
  `fetchAll`, `fetchOne`, `fetchOptional`, `fetchValue`, `fetchValues`, with
  parameters as tuples, `Only` or records deriving `ToParams`.
* Rows are decoded with `FromRow` (GHC generics, no more generics-eot):
  records match columns by name, tuples by position, and any missing, extra
  or duplicate column is an error.
* Values are decoded with `FromField`, which checks the PostgreSQL type of
  each column. The `PGText`, `PGBool`, `PGInteger`... wrappers are gone: use
  `Only`, `fetchValue` or `fetchValues`.
* `numeric` decodes to `Scientific` (or `Integer`), no longer to `Float`.
* Errors are exceptions of a hierarchy under `PoseidonException` (`SqlError`
  with the SQLSTATE and all fields, `ConnectionError`, `DecodeError`...);
  `ExceptionText` and `ExceptionPostgreSQL` are gone. Nothing is printed to
  stdout any more.
* Modules: `Database.Poseidon` re-exports the API; `Data.Poseidon` and
  `Database.Poseidon.Internal` are gone.
* Requires GHC 9.6 or later, postgresql-libpq 0.11 and libpq 14 or later.

### Fixed

* Integers of every size decode correctly (an `int4` was read as 0).
* `numeric` values are exact (`12.5` was read as `1.8e-40`).
* `timestamptz` keeps its fractional seconds.
* `NULL` decodes to `Nothing` only, instead of `""` or garbage.
* Empty arrays and `NULL` elements of arrays decode.
* Statements without a result set (DDL, `UPDATE`) no longer fail with
  "Wrong result status".
* Rows are decoded sequentially, in order (no thread per row any more).

### Added

* A connection pool (`Database`): health checks of idle connections, maximum
  lifetime, acquire timeout, purge after a server restart, statistics and an
  event hook for logs and metrics.
* Settings: connect timeout, statement timeout, application name, session
  parameters, an `afterConnect` hook, a connection string read on each
  connection (rotating passwords).
* Transactions (`transaction`, `transactionWith`, `rollbackAfter`), nested as
  savepoints, with isolation level, access mode and deferrable.
* Retries with exponential backoff and jitter, only when safe: statements
  that certainly did not run, serialization failures and deadlocks, whole
  transactions with `runTransaction`. A lost `COMMIT` raises
  `TransactionOutcomeUnknown`.
* Interruptible statements: an async exception (`timeout`, `cancel`) cancels
  the statement on the server and keeps the connection usable.
* `executeMany`, pipelined; `foldRows` and `forEachRow`,
  streaming in single-row mode; `copyIn` for `COPY FROM STDIN`.
* Parameters sent separately from the SQL, in binary format where typed.
* New types: `Int16`, `Int32`, `Int`, `Integer`, `Scientific`, `Float`,
  `Char`, `String`, lazy `Text`, `Day`, `TimeOfDay`, `LocalTime`,
  `ZonedTime`, `CalendarDiffTime` (`interval`), `Json a`, `PGArray`,
  `Vector`, `RawValue`, `Oid`.
* Extension points: `refineField`, `enumField`, `userTypeField`,
  `arrayField`, `textParam`, `binaryParam`, hand-written `RowDecoder`s.
* Named queries loaded from `.sql` files (`Database.Poseidon.Queries`).
* Unit and integration tests, CI on GHC 9.6 to 9.12 and PostgreSQL 15 to 18.

## 0.1.0.0 -- 2019-09-22

* First version. Released on an unsuspecting world.
