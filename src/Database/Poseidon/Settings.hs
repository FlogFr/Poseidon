-- |
-- Module      : Database.Poseidon.Settings
-- Copyright   : (c) 2019-2026 Florian Grignon
-- License     : BSD-3-Clause
--
-- Settings of connections and of the pool.
module Database.Poseidon.Settings
  ( Settings (..)
  , defaultSettings
  , Event (..)
  ) where

import Control.Exception (SomeException)
import Data.Text (Text)
import Data.Time.Clock (NominalDiffTime)
import Database.Poseidon.Internal.Connection (Connection)
import Database.Poseidon.Retry (RetryPolicy, defaultRetryPolicy)

-- | How to connect, and how the pool behaves.
--
-- @
-- db <- 'Database.Poseidon.newDatabase' ('defaultSettings' \"postgresql://app@db.internal/app\")
--   { 'poolSize' = 20
--   , 'statementTimeout' = Just 30
--   }
-- @
data Settings = Settings
  { connectionString :: IO Text
  -- ^ A libpq connection string, @key=value@ pairs or a URI: see
  -- <https://www.postgresql.org/docs/current/libpq-connect.html#LIBPQ-CONNSTRING>.
  -- Run for each new connection: it may fetch a short-lived password.
  -- The usual @PG*@ environment variables and @~\/.pgpass@ apply.
  , connectTimeout :: !NominalDiffTime
  -- ^ Give up opening a connection after this long. Default 10 s.
  , applicationName :: !(Maybe Text)
  -- ^ @application_name@ of the sessions, unless the connection string or
  -- @PGAPPNAME@ sets one. Default @poseidon@.
  , statementTimeout :: !(Maybe NominalDiffTime)
  -- ^ @statement_timeout@ of the sessions. Default none.
  , sessionParameters :: ![(Text, Text)]
  -- ^ Other settings of the sessions, such as @(\"lock_timeout\", \"5s\")@ or
  -- @(\"search_path\", \"app\")@, applied in one round trip when the
  -- connection opens.
  , afterConnect :: Connection -> IO ()
  -- ^ Run on each new connection, after the session settings. Default
  -- nothing.
  , poolSize :: !Int
  -- ^ Connections in the pool at most. Default 10.
  , acquireTimeout :: !(Maybe NominalDiffTime)
  -- ^ Give up waiting for a connection of the pool after this long, with
  -- 'Database.Poseidon.Error.PoolTimeout'. Default 30 s.
  , idleTimeout :: !NominalDiffTime
  -- ^ Close connections of the pool unused for this long. At least 0.5 s.
  -- Default 5 minutes.
  , maxLifetime :: !(Maybe NominalDiffTime)
  -- ^ Close connections of the pool older than this, when they are given
  -- back: picks up a new server after a failover or a DNS change. Default
  -- 1 hour.
  , healthCheckAfter :: !(Maybe NominalDiffTime)
  -- ^ Check, with an empty query, that a connection of the pool unused for
  -- this long still works before handing it out. Default 5 s. 'Nothing'
  -- never checks, 'Just' 0 always checks.
  , retryPolicy :: !RetryPolicy
  -- ^ Retries of the statements and transactions run on the pool.
  , onEvent :: Event -> IO ()
  -- ^ Called on events of the pool, for logs and metrics. Default nothing.
  }

-- | Settings with the defaults, for this connection string.
defaultSettings :: Text -> Settings
defaultSettings conninfo =
  Settings
    { connectionString = pure conninfo
    , connectTimeout = 10
    , applicationName = Just "poseidon"
    , statementTimeout = Nothing
    , sessionParameters = []
    , afterConnect = \_ -> pure ()
    , poolSize = 10
    , acquireTimeout = Just 30
    , idleTimeout = 300
    , maxLifetime = Just 3600
    , healthCheckAfter = Just 5
    , retryPolicy = defaultRetryPolicy
    , onEvent = \_ -> pure ()
    }

-- | What happened in the pool.
data Event
  = -- | A connection opened, to the backend of this process ID.
    ConnectionOpened !Int
  | -- | A connection was closed, for this reason.
    ConnectionClosed !Int !Text
  | -- | Opening a connection failed.
    ConnectionFailed !SomeException
  | -- | A connection of the pool failed its health check and was closed.
    HealthCheckFailed !Int !SomeException
  | -- | The attempt (from 1) failed with this error, and the work runs again
    -- after this delay.
    Retrying !Int !NominalDiffTime !SomeException
  deriving stock (Show)
