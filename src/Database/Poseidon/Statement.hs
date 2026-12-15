-- |
-- Module      : Database.Poseidon.Statement
-- Copyright   : (c) 2019-2026 Florian Grignon
-- License     : BSD-3-Clause
--
-- Running statements and transactions.
--
-- Each function runs on an 'Executor': a 'Database' (a connection of the
-- pool for the duration of the call, with retries of what is safe to retry)
-- or a 'Connection' (for instance inside a transaction).
module Database.Poseidon.Statement
  ( -- * Statements
    execute
  , execute_
  , executeMany
  , fetchAll
  , fetchOne
  , fetchOptional
  , fetchValue
  , fetchValues

    -- * Streaming
  , foldRows
  , forEachRow

    -- * COPY
  , copyIn

    -- * Transactions
  , transaction
  , transactionWith
  , runTransaction
  , runTransactionWith
  , rollbackAfter
  , TransactionMode (..)
  , IsolationLevel (..)
  , AccessMode (..)
  , defaultTransactionMode
  ) where

import Control.Exception (throwIO)
import Control.Monad (unless)
import Data.ByteString (ByteString)
import Data.IORef
import Data.Int (Int64)
import Database.Poseidon.Database
import Database.Poseidon.Error (ResultError (..))
import Database.Poseidon.FromField (FromField)
import Database.Poseidon.FromRow
import Database.Poseidon.Internal.Connection
import Database.Poseidon.Retry (RetryContext (..))
import Database.Poseidon.ToField (ToParams (..))
import Database.Poseidon.Types (Only (..), Query, describeQuery)
import Database.PostgreSQL.LibPQ qualified as PQ

-- | Run a statement; returns the number of rows it affected (inserted,
-- updated, deleted...).
--
-- @
-- n <- 'execute' db \"UPDATE users SET active = false WHERE last_seen < $1\" ('Only' cutoff)
-- @
execute :: (Executor e, ToParams p) => e -> Query -> p -> IO Int64
execute e q p = runStatement e $ \conn -> execCommand conn q (toParams p)

-- | Run a statement without parameters.
execute_ :: Executor e => e -> Query -> IO Int64
execute_ e q = execute e q ()

-- | Run a statement once for each set of parameters, atomically (in a
-- transaction, or a savepoint inside one). Returns the number of rows
-- affected in all.
--
-- Statements are pipelined: sent in batches without waiting for each
-- result, so a batch costs about one round trip.
--
-- @
-- 'executeMany' db \"INSERT INTO tags (post_id, tag) VALUES ($1, $2)\" [(post, t) | t <- tags]
-- @
executeMany :: (Executor e, ToParams p) => e -> Query -> [p] -> IO Int64
executeMany _ _ [] = pure 0
executeMany e q ps = runStatement e $ \conn ->
  withTransactionMode defaultTransactionMode conn $
    pipelineStatements conn q (map toParams ps)

-- | Run a query; returns all its rows.
--
-- @
-- users <- 'fetchAll' db \"SELECT id, name FROM users WHERE team = $1\" ('Only' team) :: IO [User]
-- @
--
-- Use 'foldRows' for results too large to hold in memory.
fetchAll :: (Executor e, ToParams p, FromRow r) => e -> Query -> p -> IO [r]
fetchAll e q p = runStatement e $ \conn -> do
  res <- execStatement conn q (toParams p)
  requireResultSet q res
  decodeRows rowDecoder (describeQuery q) res

-- | Run a query that returns exactly one row. Throws 'NoRows' or
-- 'TooManyRows' otherwise.
fetchOne :: (Executor e, ToParams p, FromRow r) => e -> Query -> p -> IO r
fetchOne e q p =
  fetchOptional e q p >>= \case
    Just r -> pure r
    Nothing -> throwIO (NoRows (describeQuery q))

-- | Run a query that returns at most one row. Throws 'TooManyRows'
-- otherwise.
fetchOptional :: (Executor e, ToParams p, FromRow r) => e -> Query -> p -> IO (Maybe r)
fetchOptional e q p = runStatement e $ \conn -> do
  res <- execStatement conn q (toParams p)
  requireResultSet q res
  PQ.Row n <- PQ.ntuples res
  case n of
    0 -> pure Nothing
    1 -> Just <$> decodeRow rowDecoder (describeQuery q) res 0
    _ -> throwIO (TooManyRows (fromIntegral n) (describeQuery q))

-- | Run a query that returns exactly one row of one column.
--
-- @
-- total <- 'fetchValue' db \"SELECT count(*) FROM users\" () :: IO Int64
-- @
fetchValue :: (Executor e, ToParams p, FromField v) => e -> Query -> p -> IO v
fetchValue e q p = fromOnly <$> fetchOne e q p

-- | Run a query that returns one column; returns its values.
fetchValues :: (Executor e, ToParams p, FromField v) => e -> Query -> p -> IO [v]
fetchValues e q p = map fromOnly <$> fetchAll e q p

requireResultSet :: Query -> PQ.Result -> IO ()
requireResultSet q res = do
  status <- PQ.resultStatus res
  unless (status == PQ.TuplesOk) $ throwIO (NoResultSet (describeQuery q))

-- | Run a query and fold its rows as they arrive, in constant memory.
--
-- The connection is held until the end, and runs nothing else meanwhile
-- (a statement run on it from the step throws). When the step throws, the
-- query is cancelled. Never retried, as the step may have side effects.
--
-- @
-- total <- 'foldRows' db \"SELECT amount FROM payments\" () 0 $ \\acc ('Only' amount) ->
--   pure $! acc + amount
-- @
foldRows :: (Executor e, ToParams p, FromRow r) => e -> Query -> p -> s -> (s -> r -> IO s) -> IO s
foldRows e q p initial step = runSession e $ \conn -> do
  plan <- newIORef Nothing
  let getter res =
        readIORef plan >>= \case
          Just get -> pure get
          Nothing -> do
            columns <- resultColumns res
            get <- either throwIO pure (planRow rowDecoder (describeQuery q) columns)
            writeIORef plan (Just get)
            pure get
  (s, isQuery) <- streamStatement conn q (toParams p) initial $ \acc res row -> do
    get <- getter res
    r <- get res row
    step acc r
  unless isQuery $ throwIO (NoResultSet (describeQuery q))
  pure s

-- | Run a query and an action on each row as it arrives. See 'foldRows'.
forEachRow :: (Executor e, ToParams p, FromRow r) => e -> Query -> p -> (r -> IO ()) -> IO ()
forEachRow e q p action = foldRows e q p () (const action)

-- | Run @COPY table FROM STDIN@: the producer sends the data, in the format
-- of the statement (text, CSV or binary), in chunks of any size. Returns the
-- number of rows copied. When the producer throws, nothing is copied.
--
-- @
-- 'copyIn' db \"COPY points (x, y) FROM STDIN (FORMAT csv)\" $ \\send ->
--   forM_ points $ \\(x, y) -> send (encodeUtf8 (tshow x <> \",\" <> tshow y <> \"\\n\"))
-- @
copyIn :: Executor e => e -> Query -> ((ByteString -> IO ()) -> IO ()) -> IO Int64
copyIn e q producer = runSession e $ \conn -> copyInStatement conn q producer

-- | Run the action in a transaction: committed when it returns, rolled back
-- when it throws. On a 'Connection' already in a transaction, it runs in a
-- savepoint: an error rolls back the savepoint only.
--
-- Never retried: see 'runTransaction'.
--
-- @
-- 'transaction' db $ \\conn -> do
--   _ <- 'execute' conn \"UPDATE accounts SET balance = balance - $1 WHERE id = $2\" (amount, from)
--   'execute' conn \"UPDATE accounts SET balance = balance + $1 WHERE id = $2\" (amount, to)
-- @
transaction :: Executor e => e -> (Connection -> IO a) -> IO a
transaction = transactionWith defaultTransactionMode

-- | 'transaction' with an isolation level or an access mode.
transactionWith :: Executor e => TransactionMode -> e -> (Connection -> IO a) -> IO a
transactionWith mode e action =
  runSession e $ \conn -> withTransactionMode mode conn (action conn)

-- | Run the action in a transaction, and run it again (on a new transaction)
-- after a serialization failure, a deadlock, a lock timeout or a lost
-- connection, following the 'Database.Poseidon.Settings.retryPolicy'.
--
-- The action must be safe to run again: no side effects outside of the
-- database, or idempotent ones.
--
-- @
-- 'runTransactionWith' 'defaultTransactionMode' {'isolationLevel' = Just 'Serializable'} db $ \\conn -> ...
-- @
runTransaction :: Database -> (Connection -> IO a) -> IO a
runTransaction = runTransactionWith defaultTransactionMode

-- | 'runTransaction' with an isolation level or an access mode.
runTransactionWith :: TransactionMode -> Database -> (Connection -> IO a) -> IO a
runTransactionWith mode db action =
  retryingOn db TransactionBody $
    withConnection db $ \conn -> withTransactionMode mode conn (action conn)

-- | Run the action in a transaction that is always rolled back (a savepoint
-- inside a transaction): for tests and dry runs.
rollbackAfter :: Executor e => e -> (Connection -> IO a) -> IO a
rollbackAfter e action = runSession e $ \conn -> withRollback conn (action conn)
