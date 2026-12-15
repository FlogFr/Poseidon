{-# LANGUAGE ExistentialQuantification #-}

-- |
-- Module      : Database.Poseidon.Error
-- Copyright   : (c) 2019-2026 Florian Grignon
-- License     : BSD-3-Clause
--
-- The exceptions Poseidon throws.
--
-- Every exception of this module is also a 'PoseidonException', so one
-- handler catches them all:
--
-- @
-- 'Control.Exception.handle' (\\(e :: 'PoseidonException') -> ...) action
-- @
--
-- Errors reported by the server are 'SqlError's: match on 'sqlErrorKind' (or
-- on 'sqlState' directly) to handle one of them, for instance a unique
-- violation.
module Database.Poseidon.Error
  ( -- * Root of the hierarchy
    PoseidonException (..)
  , toPoseidonException
  , fromPoseidonException

    -- * Errors reported by PostgreSQL
  , SqlError (..)
  , SqlErrorKind (..)
  , sqlErrorKind
  , sqlErrorClass

    -- * Connection errors
  , ConnectionError (..)
  , ConnectionPhase (..)

    -- * Result and mapping errors
  , DecodeError (..)
  , ResultError (..)

    -- * Other errors
  , UsageError (..)
  , TransactionOutcomeUnknown (..)
  , PoolTimeout (..)

    -- * Predicates
  , isTransient
  , isConnectionError
  , isAsyncException
  ) where

import Control.Exception
  ( Exception (..)
  , SomeAsyncException
  , SomeException
  )
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time.Clock (NominalDiffTime)
import Data.Typeable (cast)

-- | The root of every exception thrown by Poseidon.
data PoseidonException = forall e. Exception e => PoseidonException e

instance Show PoseidonException where
  showsPrec p (PoseidonException e) = showsPrec p e

instance Exception PoseidonException where
  displayException (PoseidonException e) = displayException e

-- | For the 'toException' of an exception under 'PoseidonException'.
toPoseidonException :: Exception e => e -> SomeException
toPoseidonException = toException . PoseidonException

-- | For the 'fromException' of an exception under 'PoseidonException'.
fromPoseidonException :: Exception e => SomeException -> Maybe e
fromPoseidonException x = do
  PoseidonException e <- fromException x
  cast e

-- | An error reported by the server, with the fields of its error report.
--
-- See <https://www.postgresql.org/docs/current/protocol-error-fields.html>.
data SqlError = SqlError
  { sqlState :: !Text
  -- ^ The SQLSTATE code, such as @23505@.
  , sqlSeverity :: !Text
  -- ^ @ERROR@, @FATAL@ or @PANIC@.
  , sqlMessage :: !Text
  -- ^ The primary, human readable message.
  , sqlDetail :: !(Maybe Text)
  , sqlHint :: !(Maybe Text)
  , sqlPosition :: !(Maybe Int)
  -- ^ Position of the error in the statement, in characters, from 1.
  , sqlSchema :: !(Maybe Text)
  , sqlTable :: !(Maybe Text)
  , sqlColumn :: !(Maybe Text)
  , sqlConstraint :: !(Maybe Text)
  , sqlStatement :: !Text
  -- ^ The statement that failed (shortened when long). Parameters are never
  -- included.
  }
  deriving stock (Eq, Show)

instance Exception SqlError where
  toException = toPoseidonException
  fromException = fromPoseidonException
  displayException e =
    Text.unpack . Text.intercalate "\n" $
      [sqlSeverity e <> " " <> sqlState e <> ": " <> sqlMessage e]
        <> maybe [] (\d -> ["DETAIL: " <> d]) (sqlDetail e)
        <> maybe [] (\h -> ["HINT: " <> h]) (sqlHint e)
        <> maybe [] (\c -> ["CONSTRAINT: " <> c]) (sqlConstraint e)
        <> ["STATEMENT: " <> sqlStatement e | not (Text.null (sqlStatement e))]

-- | The SQLSTATE codes an application most often needs to tell apart.
--
-- 'OtherSqlError' covers the others: look at 'sqlState' for them.
data SqlErrorKind
  = -- | 23505
    UniqueViolation
  | -- | 23503
    ForeignKeyViolation
  | -- | 23502
    NotNullViolation
  | -- | 23514
    CheckViolation
  | -- | 23P01
    ExclusionViolation
  | -- | Any other integrity constraint violation (class 23).
    IntegrityViolation
  | -- | Class 22: invalid input, division by zero, value out of range...
    DataException
  | -- | 40001: retry the transaction.
    SerializationFailure
  | -- | 40P01: retry the transaction.
    DeadlockDetected
  | -- | 55P03: @lock_timeout@ elapsed, or @NOWAIT@ could not lock.
    LockNotAvailable
  | -- | 57014: @statement_timeout@ elapsed, or the statement was cancelled.
    QueryCanceled
  | -- | 25P02: a statement failed earlier in this transaction.
    InFailedTransaction
  | -- | 25006: writing in a read-only transaction.
    ReadOnlyTransaction
  | -- | 25P03
    IdleInTransactionTimeout
  | -- | 42601
    SyntaxError
  | -- | 42P01
    UndefinedTable
  | -- | 42703
    UndefinedColumn
  | -- | 42883
    UndefinedFunction
  | -- | 42501
    InsufficientPrivilege
  | -- | P0001: @RAISE EXCEPTION@ in PL/pgSQL.
    RaiseException
  | -- | 53300
    TooManyConnections
  | -- | 57P01, 57P02: the server is shutting down.
    AdminShutdown
  | -- | 57P03: the server is starting up or in recovery.
    CannotConnectNow
  | OtherSqlError
  deriving stock (Eq, Ord, Show, Enum, Bounded)

-- | The kind of a server error, from its SQLSTATE.
sqlErrorKind :: SqlError -> SqlErrorKind
sqlErrorKind e = case sqlState e of
  "23505" -> UniqueViolation
  "23503" -> ForeignKeyViolation
  "23502" -> NotNullViolation
  "23514" -> CheckViolation
  "23P01" -> ExclusionViolation
  "40001" -> SerializationFailure
  "40P01" -> DeadlockDetected
  "55P03" -> LockNotAvailable
  "57014" -> QueryCanceled
  "25P02" -> InFailedTransaction
  "25006" -> ReadOnlyTransaction
  "25P03" -> IdleInTransactionTimeout
  "42601" -> SyntaxError
  "42P01" -> UndefinedTable
  "42703" -> UndefinedColumn
  "42883" -> UndefinedFunction
  "42501" -> InsufficientPrivilege
  "P0001" -> RaiseException
  "53300" -> TooManyConnections
  "57P01" -> AdminShutdown
  "57P02" -> AdminShutdown
  "57P03" -> CannotConnectNow
  code -> case Text.take 2 code of
    "23" -> IntegrityViolation
    "22" -> DataException
    _ -> OtherSqlError

-- | The class of a SQLSTATE: its first two characters (@23@ for integrity
-- constraint violations, @40@ for transaction rollbacks...).
sqlErrorClass :: SqlError -> Text
sqlErrorClass = Text.take 2 . sqlState

-- | When a connection error happened, which tells whether the statement may
-- have run.
data ConnectionPhase
  = -- | While opening the connection: nothing ran.
    WhileConnecting
  | -- | Before the statement took effect: it did not reach the server, or
    -- the server ended the session (reporting why) before the statement
    -- completed.
    BeforeExecution
  | -- | While the statement ran or its result was read: it may have run.
    DuringExecution
  deriving stock (Eq, Ord, Show, Enum, Bounded)

-- | The connection could not be opened, or was lost.
data ConnectionError = ConnectionError
  { connectionErrorMessage :: !Text
  , connectionErrorSqlState :: !(Maybe Text)
  -- ^ Set when the server sent the reason, such as @57P01@ (terminated by an
  -- administrator).
  , connectionErrorPhase :: !ConnectionPhase
  }
  deriving stock (Eq, Show)

instance Exception ConnectionError where
  toException = toPoseidonException
  fromException = fromPoseidonException
  displayException e =
    "connection error ("
      <> phase (connectionErrorPhase e)
      <> maybe "" (\s -> ", SQLSTATE " <> Text.unpack s) (connectionErrorSqlState e)
      <> "): "
      <> Text.unpack (connectionErrorMessage e)
    where
      phase = \case
        WhileConnecting -> "while connecting"
        BeforeExecution -> "before execution"
        DuringExecution -> "during execution"

-- | A row could not be mapped to the requested type: a missing, unexpected or
-- ambiguous column, a column whose PostgreSQL type does not fit the Haskell
-- type, an unexpected @NULL@, or a value that could not be decoded.
data DecodeError = DecodeError
  { decodeErrorColumn :: !(Maybe Text)
  -- ^ The column concerned, when there is one.
  , decodeErrorMessage :: !Text
  , decodeErrorStatement :: !Text
  }
  deriving stock (Eq, Show)

instance Exception DecodeError where
  toException = toPoseidonException
  fromException = fromPoseidonException
  displayException e =
    Text.unpack $
      "cannot decode the result"
        <> maybe "" (\c -> " (column " <> c <> ")") (decodeErrorColumn e)
        <> ": "
        <> decodeErrorMessage e
        <> (if Text.null (decodeErrorStatement e) then "" else "\nSTATEMENT: " <> decodeErrorStatement e)

-- | The statement did not return what the function expects.
data ResultError
  = -- | 'Database.Poseidon.fetchOne' or 'Database.Poseidon.fetchValue' got no row.
    NoRows !Text
  | -- | Expected at most one row, got this many.
    TooManyRows !Int !Text
  | -- | The statement returned no result set (it is not a query): use
    -- 'Database.Poseidon.execute'.
    NoResultSet !Text
  deriving stock (Eq, Show)

instance Exception ResultError where
  toException = toPoseidonException
  fromException = fromPoseidonException
  displayException = \case
    NoRows q -> "the statement returned no row, one was expected" <> stmt q
    TooManyRows n q -> "the statement returned " <> show n <> " rows, at most one was expected" <> stmt q
    NoResultSet q -> "the statement returned no result set (use execute for statements without rows)" <> stmt q
    where
      stmt q = if Text.null q then "" else "\nSTATEMENT: " <> Text.unpack q

-- | The library was used in a way it does not support, for instance a query
-- run on a connection while a stream reads from it.
newtype UsageError = UsageError Text
  deriving stock (Eq, Show)

instance Exception UsageError where
  toException = toPoseidonException
  fromException = fromPoseidonException
  displayException (UsageError msg) = Text.unpack msg

-- | The connection was lost while @COMMIT@ ran: the transaction may or may
-- not have been committed. It is never retried.
newtype TransactionOutcomeUnknown = TransactionOutcomeUnknown Text
  deriving stock (Eq, Show)

instance Exception TransactionOutcomeUnknown where
  toException = toPoseidonException
  fromException = fromPoseidonException
  displayException (TransactionOutcomeUnknown msg) =
    "the connection was lost during COMMIT, the transaction may or may not have been committed: "
      <> Text.unpack msg

-- | No connection became available in the pool within the acquire timeout.
newtype PoolTimeout = PoolTimeout NominalDiffTime
  deriving stock (Eq, Show)

instance Exception PoolTimeout where
  toException = toPoseidonException
  fromException = fromPoseidonException
  displayException (PoolTimeout t) =
    "no connection available in the pool after " <> show t

-- | Whether an error is worth retrying: a lost connection, a serialization
-- failure, a deadlock, a lock timeout, too many connections or a server
-- starting up.
--
-- Whether it is /safe/ to retry depends on what ran: see
-- "Database.Poseidon.Retry".
isTransient :: SomeException -> Bool
isTransient e
  | isConnectionError e = True
  | Just sqlErr <- fromException e =
      sqlErrorKind sqlErr
        `elem` [ SerializationFailure
               , DeadlockDetected
               , LockNotAvailable
               , TooManyConnections
               , CannotConnectNow
               ]
  | otherwise = False

-- | Whether this is a 'ConnectionError'.
isConnectionError :: SomeException -> Bool
isConnectionError e = isJust (fromException e :: Maybe ConnectionError)

-- | Whether this is an asynchronous exception (a timeout, 'Control.Concurrent.killThread'...).
isAsyncException :: SomeException -> Bool
isAsyncException e = isJust (fromException e :: Maybe SomeAsyncException)
