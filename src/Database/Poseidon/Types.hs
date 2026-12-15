-- |
-- Module      : Database.Poseidon.Types
-- Copyright   : (c) 2019-2026 Florian Grignon
-- License     : BSD-3-Clause
--
-- Small types shared by the rest of the library.
module Database.Poseidon.Types
  ( -- * Statements
    Query (..)
  , queryText
  , fromText
  , describeQuery

    -- * Wrappers
  , Only (..)
  , PGArray (..)
  , Json (..)
  , RawValue (..)
  ) where

import Data.ByteString (ByteString)
import Data.String (IsString (..))
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text
import Data.Text.Encoding.Error qualified as Text
import Database.PostgreSQL.LibPQ (Oid)
import GHC.Generics (Generic)

-- | The text of a SQL statement, UTF-8 encoded.
--
-- Write it as a string literal (with @OverloadedStrings@), build it with
-- 'fromText', or load it from a @.sql@ file with "Database.Poseidon.Queries".
-- Parameters are written @$1@, @$2@... and passed separately: they are
-- never spliced into the text.
--
-- 'Semigroup' concatenates statements. Never use it to put a value in a
-- statement: pass the value as a parameter.
newtype Query = Query {queryBytes :: ByteString}
  deriving stock (Eq, Ord)
  deriving newtype (Semigroup, Monoid)

instance IsString Query where
  fromString = fromText . Text.pack

instance Show Query where
  showsPrec p = showsPrec p . queryText

-- | A statement from its text.
fromText :: Text -> Query
fromText = Query . Text.encodeUtf8

-- | The text of a statement.
queryText :: Query -> Text
queryText = Text.decodeUtf8With Text.lenientDecode . queryBytes

-- | The statement, shortened to fit in an error message.
describeQuery :: Query -> Text
describeQuery q
  | Text.length t > limit = Text.take limit t <> "..."
  | otherwise = t
  where
    t = Text.strip (queryText q)
    limit = 500

-- | A row of one column, or the parameters of a statement with one
-- parameter.
--
-- @
-- 'Database.Poseidon.fetchAll' db \"SELECT name FROM users WHERE age > $1\" ('Only' 18) :: IO ['Only' Text]
-- @
newtype Only a = Only {fromOnly :: a}
  deriving stock (Eq, Ord, Show, Read, Functor, Foldable, Traversable, Generic)

-- | A one-dimensional PostgreSQL array, as a list.
--
-- @'PGArray' ['Maybe' a]@ allows @NULL@ elements; @'PGArray' a@ refuses them.
-- "Data.Vector" vectors are arrays too.
newtype PGArray a = PGArray {fromPGArray :: [a]}
  deriving stock (Eq, Ord, Show, Read, Functor, Foldable, Traversable, Generic)

-- | A value stored as @json@ or @jsonb@, through its aeson instances.
--
-- @
-- data Settings = Settings {theme :: Text, fontSize :: Int}
--   deriving (Generic, FromJSON, ToJSON)
--
-- 'Database.Poseidon.fetchValue' db \"SELECT settings FROM users WHERE id = $1\" ('Only' uid) :: IO ('Json' Settings)
-- @
newtype Json a = Json {fromJson :: a}
  deriving stock (Eq, Ord, Show, Read, Functor, Foldable, Traversable, Generic)

-- | A value as the server sent it, in binary format, with its type: to decode
-- a type Poseidon does not know, or to look at what the server sends.
data RawValue = RawValue
  { rawOid :: !Oid
  , rawBytes :: !(Maybe ByteString)
  -- ^ 'Nothing' for @NULL@.
  }
  deriving stock (Eq, Show)
