{-# LANGUAGE MultiWayIf #-}

-- |
-- Module      : Database.Poseidon.Database
-- Copyright   : (c) 2019-2026 Florian Grignon
-- License     : BSD-3-Clause
--
-- A pool of connections, and the 'Executor' class that lets statements run
-- on the pool or on one connection.
module Database.Poseidon.Database
  ( -- * Connections
    Connection
  , connect
  , close
  , backendPid
  , serverVersion

    -- * Pool
  , Database
  , newDatabase
  , withDatabase
  , closeDatabase
  , withConnection
  , ping
  , databaseSettings
  , DatabaseStats (..)
  , databaseStats

    -- * Running statements
  , Executor (..)
  , retryingOn
  ) where

import Control.Exception
import Control.Monad (void, when)
import Data.IORef
import Data.Map.Strict qualified as Map
import Data.Pool
  ( LocalPool
  , Pool
  , defaultPoolConfig
  , destroyAllResources
  , destroyResource
  , newPool
  , putResource
  , setNumStripes
  , takeResource
  )
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text
import Data.Time.Clock (NominalDiffTime)
import Database.Poseidon.Error
import Database.Poseidon.Internal.Connection
import Database.Poseidon.Retry
import Database.Poseidon.Settings
import System.Timeout (timeout)

-- | Open a connection, outside of any pool. Close it with 'close'.
--
-- Only the connection settings apply: 'connectionString',
-- 'connectTimeout', 'applicationName', 'statementTimeout',
-- 'sessionParameters' and 'afterConnect'.
connect :: Settings -> IO Connection
connect settings = do
  info <- connectionString settings
  conn <-
    openConnection
      ConnectOptions
        { connectInfo = Text.encodeUtf8 info
        , connectTimeoutAfter = connectTimeout settings
        , connectApplicationName = applicationName settings
        , connectSessionParameters =
            maybe [] (\t -> [("statement_timeout", milliseconds t)]) (statementTimeout settings)
              <> sessionParameters settings
        }
  afterConnect settings conn `onException` closeConnection conn
  pure conn
  where
    milliseconds t = Text.pack (show (ceiling (t * 1000) :: Integer)) <> "ms"

-- | Close a connection. Closing it again does nothing.
close :: Connection -> IO ()
close = closeConnection

-- | The process ID of the server backend of the connection, as in
-- @pg_stat_activity@.
backendPid :: Connection -> Int
backendPid = connBackendPid

-- | The version of the server, for instance @180001@ for 18.1.
serverVersion :: Connection -> Int
serverVersion = connServerVersion

-- | A pool of connections. Connections open when needed, up to 'poolSize'.
--
-- Safe to share between threads.
data Database = Database
  { dbPool :: !(Pool Connection)
  , dbSettings :: !Settings
  , dbClosed :: !(IORef Bool)
  , dbCounters :: !(IORef DatabaseStats)
  , dbCloseReasons :: !(IORef (Map.Map Int Text))
  }

-- | Counters of the pool.
data DatabaseStats = DatabaseStats
  { statsOpen :: !Int
  -- ^ Connections open now.
  , statsInUse :: !Int
  -- ^ Connections handed out now.
  , statsOpened :: !Int
  -- ^ Connections opened since the pool was created.
  , statsClosed :: !Int
  -- ^ Connections closed since the pool was created.
  }
  deriving stock (Eq, Show)

-- | The settings of the pool.
databaseSettings :: Database -> Settings
databaseSettings = dbSettings

-- | Counters of the pool.
databaseStats :: Database -> IO DatabaseStats
databaseStats = readIORef . dbCounters

count :: Database -> (DatabaseStats -> DatabaseStats) -> IO ()
count db f = atomicModifyIORef' (dbCounters db) (\s -> (f s, ()))

-- | Create a pool. No connection opens until one is needed: call 'ping' to
-- check the settings at startup.
newDatabase :: Settings -> IO Database
newDatabase settings = do
  when (poolSize settings < 1) $
    throwIO (UsageError "poolSize must be at least 1")
  when (idleTimeout settings < 0.5) $
    throwIO (UsageError "idleTimeout must be at least 0.5 seconds")
  closed <- newIORef False
  counters <- newIORef (DatabaseStats 0 0 0 0)
  reasons <- newIORef Map.empty
  let create = do
        conn <-
          connect settings `catch` \(e :: SomeException) -> do
            when (not (isAsyncException e)) $ onEvent settings (ConnectionFailed e)
            throwIO e
        atomicModifyIORef' counters (\s -> (s {statsOpen = statsOpen s + 1, statsOpened = statsOpened s + 1}, ()))
        onEvent settings (ConnectionOpened (connBackendPid conn))
        pure conn
      destroy conn = do
        closeConnection conn
        reason <- atomicModifyIORef' reasons $ \m ->
          (Map.delete (connBackendPid conn) m, Map.findWithDefault "idle timeout" (connBackendPid conn) m)
        atomicModifyIORef' counters (\s -> (s {statsOpen = statsOpen s - 1, statsClosed = statsClosed s + 1}, ()))
        onEvent settings (ConnectionClosed (connBackendPid conn) reason)
  pool <-
    newPool . setNumStripes (Just 1) $
      defaultPoolConfig create destroy (realToFrac (idleTimeout settings)) (poolSize settings)
  pure
    Database
      { dbPool = pool
      , dbSettings = settings
      , dbClosed = closed
      , dbCounters = counters
      , dbCloseReasons = reasons
      }

-- | Close the connections of the pool. Connections in use close when they
-- are given back; the pool cannot be used any more.
closeDatabase :: Database -> IO ()
closeDatabase db = do
  writeIORef (dbClosed db) True
  destroyAllResources (dbPool db)

-- | Create a pool for the duration of an action.
withDatabase :: Settings -> (Database -> IO a) -> IO a
withDatabase settings = bracket (newDatabase settings) closeDatabase

-- | Check that a connection can be opened and used: run an empty statement.
ping :: Database -> IO ()
ping db = withConnection db pingConnection

pingConnection :: Connection -> IO ()
pingConnection conn = void (execStatement conn "" [])

-- | Run an action with a connection of the pool, given back afterwards.
--
-- A connection that is broken, or left in a transaction, is closed instead
-- of being given back.
withConnection :: Database -> (Connection -> IO a) -> IO a
withConnection db action = mask $ \restore -> do
  (conn, local) <- acquire db
  r <- restore (action conn) `onException` release db local conn
  release db local conn
  pure r

acquire :: Database -> IO (Connection, LocalPool Connection)
acquire db = do
  closed <- readIORef (dbClosed db)
  when closed $ throwIO (UsageError "the database is closed")
  r <- case acquireTimeout settings of
    Nothing -> Just <$> attempt (poolSize settings + 1)
    Just t -> timeout (micros t) (attempt (poolSize settings + 1))
  case r of
    Just ok -> do
      count db (\s -> s {statsInUse = statsInUse s + 1})
      pure ok
    Nothing -> throwIO (PoolTimeout (maybe 0 id (acquireTimeout settings)))
  where
    settings = dbSettings db
    attempt :: Int -> IO (Connection, LocalPool Connection)
    attempt n = do
      (conn, local) <- takeResource (dbPool db)
      problem <- check conn `onException` discard db local conn "interrupted health check"
      case problem of
        Nothing -> pure (conn, local)
        Just reason -> do
          discard db local conn reason
          if n <= 1
            then throwIO (ConnectionError "no healthy connection in the pool" Nothing WhileConnecting)
            else attempt (n - 1)
    check conn = do
      healthy <- isHealthy conn
      tooOld <- isTooOld settings conn
      idle <- connectionIdleTime conn
      if
        | not healthy -> pure (Just "broken")
        | tooOld -> pure (Just "max lifetime")
        | Just after <- healthCheckAfter settings, idle >= after ->
            try (pingConnection conn) >>= \case
              Right () -> pure Nothing
              Left (e :: SomeException) -> do
                when (isAsyncException e) $ throwIO e
                onEvent settings (HealthCheckFailed (connBackendPid conn) e)
                pure (Just "failed health check")
        | otherwise -> pure Nothing

release :: Database -> LocalPool Connection -> Connection -> IO ()
release db local conn = do
  count db (\s -> s {statsInUse = statsInUse s - 1})
  healthy <- isHealthy conn
  closed <- readIORef (dbClosed db)
  tooOld <- isTooOld (dbSettings db) conn
  if
    | closed -> discard db local conn "database closed"
    | not healthy -> discard db local conn "broken, or left in a transaction"
    | tooOld -> discard db local conn "max lifetime"
    | otherwise -> putResource local conn

isTooOld :: Settings -> Connection -> IO Bool
isTooOld settings conn = case maxLifetime settings of
  Nothing -> pure False
  Just limit -> (> limit) <$> connectionAge conn

discard :: Database -> LocalPool Connection -> Connection -> Text -> IO ()
discard db local conn reason = do
  atomicModifyIORef' (dbCloseReasons db) (\m -> (Map.insert (connBackendPid conn) reason m, ()))
  destroyResource (dbPool db) local conn

micros :: NominalDiffTime -> Int
micros t = max 1 (ceiling (t * 1000000))

-- | Where statements run: a 'Database' (a connection of the pool, with
-- retries) or a 'Connection'.
class Executor e where
  -- | Run work that is one statement, or one atomic batch, and may run
  -- again: on a 'Database', it is retried following the 'retryPolicy'.
  runStatement :: e -> (Connection -> IO a) -> IO a

  -- | Run work with one connection, never retried.
  runSession :: e -> (Connection -> IO a) -> IO a

instance Executor Connection where
  runStatement conn f = f conn
  runSession conn f = f conn

instance Executor Database where
  runStatement db f = retryingOn db SingleStatement (withConnection db f)
  runSession = withConnection

-- | Run work again following the 'retryPolicy' of the pool, reporting each
-- retry to 'onEvent'.
--
-- A lost connection usually means that the server restarted or failed over,
-- so that the idle connections of the pool are lost too: they are closed
-- before the next attempt.
retryingOn :: Database -> RetryContext -> IO a -> IO a
retryingOn db context =
  retrying (retryPolicy (dbSettings db)) context $ \attempt delay e -> do
    case fromException e of
      Just err | connectionErrorPhase err /= WhileConnecting -> destroyAllResources (dbPool db)
      _ -> pure ()
    onEvent (dbSettings db) (Retrying attempt delay e)
