-- |
-- Module      : Database.Poseidon
-- Copyright   : (c) 2019-2026 Florian Grignon
-- License     : BSD-3-Clause
--
-- Poseidon runs the SQL you write against PostgreSQL and maps the rows to
-- your own types. It is not an ORM.
--
-- @
-- {-# LANGUAGE DeriveAnyClass, DeriveGeneric, OverloadedStrings #-}
--
-- import Database.Poseidon
--
-- data User = User {id :: Int64, name :: Text, email :: Maybe Text}
--   deriving stock (Generic, Show)
--   deriving anyclass FromRow
--
-- main :: IO ()
-- main = 'withDatabase' ('defaultSettings' \"postgresql:\/\/localhost\/app\") $ \\db -> do
--   users <- 'fetchAll' db \"SELECT id, name, email FROM users WHERE name ILIKE $1\" ('Only' (\"a%\" :: Text))
--   mapM_ print (users :: [User])
--   'transaction' db $ \\conn -> do
--     _ <- 'execute' conn \"INSERT INTO audit (event) VALUES ($1)\" ('Only' (\"listed\" :: Text))
--     pure ()
-- @
--
-- * Statements: 'execute', 'fetchAll', 'fetchOne', 'fetchOptional',
--   'fetchValue', 'executeMany', 'foldRows', 'copyIn'.
-- * Transactions: 'transaction', 'runTransaction' (retried).
-- * Mapping: "Database.Poseidon.FromRow", "Database.Poseidon.FromField",
--   "Database.Poseidon.ToField".
-- * Errors: "Database.Poseidon.Error".
module Database.Poseidon
  ( -- * Pool and connections
    Database
  , Settings (..)
  , defaultSettings
  , newDatabase
  , withDatabase
  , closeDatabase
  , withConnection
  , ping
  , databaseSettings
  , DatabaseStats (..)
  , databaseStats
  , Event (..)
  , Connection
  , connect
  , close
  , backendPid
  , serverVersion
  , Executor

    -- * Statements
  , Query
  , fromText
  , queryText
  , execute
  , execute_
  , executeMany
  , fetchAll
  , fetchOne
  , fetchOptional
  , fetchValue
  , fetchValues
  , foldRows
  , forEachRow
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

    -- * Retries
  , RetryPolicy (..)
  , defaultRetryPolicy
  , noRetry

    -- * Mapping
  , FromRow (..)
  , FromField (..)
  , ToField (..)
  , ToParams (..)
  , Only (..)
  , PGArray (..)
  , Json (..)
  , RawValue (..)
  , Oid (..)
  , Generic

    -- * Errors
  , module Database.Poseidon.Error
  ) where

import Database.Poseidon.Database
import Database.Poseidon.Error
import Database.Poseidon.FromField (FromField (..))
import Database.Poseidon.FromRow (FromRow (..))
import Database.Poseidon.Oid (Oid (..))
import Database.Poseidon.Retry (RetryPolicy (..), defaultRetryPolicy, noRetry)
import Database.Poseidon.Settings
import Database.Poseidon.Statement
import Database.Poseidon.ToField (ToField (..), ToParams (..))
import Database.Poseidon.Types
import GHC.Generics (Generic)
