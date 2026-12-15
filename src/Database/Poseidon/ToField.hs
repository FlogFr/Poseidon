-- |
-- Module      : Database.Poseidon.ToField
-- Copyright   : (c) 2019-2026 Florian Grignon
-- License     : BSD-3-Clause
--
-- Encoding of query parameters.
--
-- Parameters are sent apart from the statement text, so they are never
-- interpreted as SQL. Most are sent in binary format with their type:
--
-- * 'Bool', integers, floats, 'Scientific', 'ByteString', 'UUID', dates and
--   times, 'CalendarDiffTime' and arrays have a fixed PostgreSQL type;
--
-- * 'Int', 'Int64' and 'Integer' are typed like integer literals in SQL:
--   @int4@ when the value fits, so that they fit where an @int4@ is
--   expected;
--
-- * 'Text', 'String', 'Char' and JSON values are sent as text with an
--   unspecified type: the server infers it from the statement, so the same
--   'Text' fits a @text@, @varchar@, enum, @json@ or @citext@ column. Add a
--   cast (@$1::text@) where the statement does not tell the type.
--
-- @NULL@ ('Nothing') is sent with an unspecified type (libpq cannot send
-- a typed @NULL@): cast it where the statement does not tell the type, as in
-- @$1::text IS NULL@.
module Database.Poseidon.ToField
  ( Param (..)
  , ToField (..)
  , ToParams (..)
  , ArrayElement (..)

    -- * Building parameters
  , binaryParam
  , textParam
  , nullParam
  , arrayParam
  , toLibpqParam

    -- * Generic parameters
  , GToParams (..)
  ) where

import Data.Aeson qualified as Aeson
import Data.ByteString (ByteString)
import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Lazy qualified as LBS
import Data.Int (Int16, Int32, Int64)
import Data.Maybe (fromMaybe, isNothing)
import Data.Proxy (Proxy (..))
import Data.Scientific (Scientific)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text
import Data.Text.Lazy qualified as LText
import Data.Time
  ( CalendarDiffTime (..)
  , Day
  , LocalTime
  , TimeOfDay
  , UTCTime
  , ZonedTime
  , zonedTimeToUTC
  )
import Data.UUID.Types (UUID)
import Data.Vector (Vector)
import Data.Vector qualified as Vector
import Database.Poseidon.Oid
import Database.Poseidon.Types (Json (..), Only (..), PGArray (..), RawValue (..))
import Database.PostgreSQL.LibPQ qualified as PQ
import GHC.Generics
import PostgreSQL.Binary.Encoding qualified as E

-- | One parameter, as sent to the server.
data Param = Param
  { paramType :: !Oid
  -- ^ Its PostgreSQL type, or OID 0 to let the server infer it.
  , paramValue :: !(Maybe ByteString)
  -- ^ 'Nothing' for @NULL@.
  , paramFormat :: !PQ.Format
  }
  deriving stock (Eq, Show)

-- | A parameter of a known type, in binary format.
binaryParam :: Oid -> E.Encoding -> Param
binaryParam oid e = Param oid (Just (E.encodingBytes e)) PQ.Binary

-- | A parameter in text format, of a type the server infers from the
-- statement: like a quoted literal, but never interpreted as SQL.
textParam :: Text -> Param
textParam t = Param (Oid 0) (Just (Text.encodeUtf8 t)) PQ.Text

-- | @NULL@, of a type the server infers.
nullParam :: Param
nullParam = Param (Oid 0) Nothing PQ.Binary

-- | The parameter in the form of @postgresql-libpq@.
toLibpqParam :: Param -> Maybe (Oid, ByteString, PQ.Format)
toLibpqParam (Param oid value format) = (\v -> (oid, v, format)) <$> value

-- | Types that can be a parameter.
class ToField a where
  toField :: a -> Param

instance ToField Param where
  toField = id

instance ToField a => ToField (Maybe a) where
  toField = maybe nullParam toField

instance ToField Bool where
  toField = binaryParam boolOid . E.bool

instance ToField Int16 where
  toField = binaryParam int2Oid . E.int2_int16

instance ToField Int32 where
  toField = binaryParam int4Oid . E.int4_int32

-- | Like an integer literal in SQL: an @int4@ when the value fits, else an
-- @int8@. So it is accepted where an @int4@ is expected (function
-- arguments, for instance), as PostgreSQL widens integers but never narrows
-- them implicitly.
instance ToField Int64 where
  toField = integerParam

-- | Like an integer literal in SQL: an @int4@ when the value fits, else an
-- @int8@.
instance ToField Int where
  toField = integerParam . fromIntegral

-- | Like an integer literal in SQL: an @int4@ or an @int8@ when the value
-- fits, else a @numeric@.
instance ToField Integer where
  toField i
    | i >= toInteger (minBound :: Int64) && i <= toInteger (maxBound :: Int64) = integerParam (fromInteger i)
    | otherwise = toField @Scientific (fromInteger i)

integerParam :: Int64 -> Param
integerParam i
  | i >= fromIntegral (minBound :: Int32) && i <= fromIntegral (maxBound :: Int32) =
      binaryParam int4Oid (E.int4_int32 (fromIntegral i))
  | otherwise = binaryParam int8Oid (E.int8_int64 i)

instance ToField Float where
  toField = binaryParam float4Oid . E.float4

instance ToField Double where
  toField = binaryParam float8Oid . E.float8

instance ToField Scientific where
  toField = binaryParam numericOid . E.numeric

instance ToField Text where
  toField = textParam

instance ToField LText.Text where
  toField = textParam . LText.toStrict

instance ToField String where
  toField = textParam . Text.pack

instance ToField Char where
  toField = textParam . Text.singleton

-- | A @bytea@.
instance ToField ByteString where
  toField = binaryParam byteaOid . E.bytea_strict

-- | A @bytea@.
instance ToField LBS.ByteString where
  toField = toField . LBS.toStrict

instance ToField UUID where
  toField = binaryParam uuidOid . E.uuid

instance ToField Day where
  toField = binaryParam dateOid . E.date

instance ToField TimeOfDay where
  toField = binaryParam timeOid . E.time_int

-- | A @timestamp@ (without time zone).
instance ToField LocalTime where
  toField = binaryParam timestampOid . E.timestamp_int

-- | A @timestamptz@.
instance ToField UTCTime where
  toField = binaryParam timestamptzOid . E.timestamptz_int

-- | A @timestamptz@.
instance ToField ZonedTime where
  toField = toField . zonedTimeToUTC

-- | An @interval@ of months and a duration.
instance ToField CalendarDiffTime where
  toField d = Param intervalOid (Just (encodeInterval d)) PQ.Binary

encodeInterval :: CalendarDiffTime -> ByteString
encodeInterval (CalendarDiffTime months time) =
  LBS.toStrict . Builder.toLazyByteString $
    Builder.int64BE (round (time * 1000000))
      <> Builder.int32BE 0
      <> Builder.int32BE (fromIntegral months)

-- | JSON, as text: fits a @json@ or a @jsonb@ column.
instance ToField Aeson.Value where
  toField = jsonParam

-- | JSON, through the 'Aeson.ToJSON' instance, as text: fits a @json@ or a
-- @jsonb@ column.
instance Aeson.ToJSON a => ToField (Json a) where
  toField (Json a) = jsonParam a

jsonParam :: Aeson.ToJSON a => a -> Param
jsonParam a = Param (Oid 0) (Just (LBS.toStrict (Aeson.encode a))) PQ.Text

instance ToField RawValue where
  toField (RawValue oid bytes) = Param oid bytes PQ.Binary

instance ToField Oid where
  toField (Oid n) = binaryParam oidOid (E.int4_word32 (fromIntegral n))

-- | A one-dimensional array.
instance ArrayElement a => ToField (PGArray a) where
  toField (PGArray xs) = arrayParam xs

-- | A one-dimensional array.
instance ArrayElement a => ToField (Vector a) where
  toField = arrayParam . Vector.toList

-- | Types that can be elements of an array parameter: they have a built-in
-- PostgreSQL type and a binary format.
--
-- 'Text' elements make a @text[]@: cast it where the statement needs
-- another type (@$1::text[]::mood[]@).
class ArrayElement a where
  -- | The type of the elements.
  elementType :: Proxy a -> Oid

  -- | The binary format of an element, 'Nothing' for @NULL@.
  encodeElement :: a -> Maybe ByteString

-- | An array of the given elements.
arrayParam :: forall a. ArrayElement a => [a] -> Param
arrayParam xs =
  Param arrayType (Just (LBS.toStrict (Builder.toLazyByteString payload))) PQ.Binary
  where
    element = elementType (Proxy @a)
    arrayType = fromMaybe (Oid 0) (arrayOidOf element)
    encoded = map encodeElement xs
    Oid elementNumber = element
    payload =
      Builder.int32BE 1
        <> Builder.int32BE (if any isNothing encoded then 1 else 0)
        <> Builder.word32BE (fromIntegral elementNumber)
        <> Builder.int32BE (fromIntegral (length xs))
        <> Builder.int32BE 1
        <> foldMap encodeOne encoded
    encodeOne = \case
      Nothing -> Builder.int32BE (-1)
      Just bytes -> Builder.int32BE (fromIntegral (LBS.length (LBS.fromStrict bytes))) <> Builder.byteString bytes

binaryElement :: (a -> E.Encoding) -> a -> Maybe ByteString
binaryElement encode = Just . E.encodingBytes . encode

instance ArrayElement a => ArrayElement (Maybe a) where
  elementType _ = elementType (Proxy @a)
  encodeElement = (>>= encodeElement)

instance ArrayElement Bool where
  elementType _ = boolOid
  encodeElement = binaryElement E.bool

instance ArrayElement Int16 where
  elementType _ = int2Oid
  encodeElement = binaryElement E.int2_int16

instance ArrayElement Int32 where
  elementType _ = int4Oid
  encodeElement = binaryElement E.int4_int32

instance ArrayElement Int64 where
  elementType _ = int8Oid
  encodeElement = binaryElement E.int8_int64

instance ArrayElement Int where
  elementType _ = int8Oid
  encodeElement = binaryElement (E.int8_int64 . fromIntegral)

instance ArrayElement Float where
  elementType _ = float4Oid
  encodeElement = binaryElement E.float4

instance ArrayElement Double where
  elementType _ = float8Oid
  encodeElement = binaryElement E.float8

instance ArrayElement Scientific where
  elementType _ = numericOid
  encodeElement = binaryElement E.numeric

instance ArrayElement Text where
  elementType _ = textOid
  encodeElement = Just . Text.encodeUtf8

instance ArrayElement String where
  elementType _ = textOid
  encodeElement = Just . Text.encodeUtf8 . Text.pack

instance ArrayElement ByteString where
  elementType _ = byteaOid
  encodeElement = Just

instance ArrayElement UUID where
  elementType _ = uuidOid
  encodeElement = binaryElement E.uuid

instance ArrayElement Day where
  elementType _ = dateOid
  encodeElement = binaryElement E.date

instance ArrayElement TimeOfDay where
  elementType _ = timeOid
  encodeElement = binaryElement E.time_int

instance ArrayElement LocalTime where
  elementType _ = timestampOid
  encodeElement = binaryElement E.timestamp_int

instance ArrayElement UTCTime where
  elementType _ = timestamptzOid
  encodeElement = binaryElement E.timestamptz_int

instance ArrayElement CalendarDiffTime where
  elementType _ = intervalOid
  encodeElement = Just . encodeInterval

-- | Elements of a @jsonb[]@.
instance ArrayElement Aeson.Value where
  elementType _ = jsonbOid
  encodeElement = binaryElement E.jsonb_ast

-- | The parameters of a statement, in order: @$1@, @$2@...
--
-- Instances: @()@ for none, 'Only' for one, tuples, a list of 'Param' for a
-- number known at run time, and records or other product types through
-- 'Generic' (fields in declaration order):
--
-- @
-- data NewUser = NewUser {name :: Text, email :: Text}
--   deriving stock Generic
--   deriving anyclass ToParams
--
-- 'Database.Poseidon.execute' db \"INSERT INTO users (name, email) VALUES ($1, $2)\" newUser
-- @
class ToParams a where
  toParams :: a -> [Param]
  default toParams :: (Generic a, GToParams (Rep a)) => a -> [Param]
  toParams = gToParams . from

instance ToParams () where
  toParams () = []

instance ToField a => ToParams (Only a) where
  toParams (Only a) = [toField a]

instance ToParams [Param] where
  toParams = id

instance (ToField a, ToField b) => ToParams (a, b)

instance (ToField a, ToField b, ToField c) => ToParams (a, b, c)

instance (ToField a, ToField b, ToField c, ToField d) => ToParams (a, b, c, d)

instance (ToField a, ToField b, ToField c, ToField d, ToField e) => ToParams (a, b, c, d, e)

instance
  (ToField a, ToField b, ToField c, ToField d, ToField e, ToField f)
  => ToParams (a, b, c, d, e, f)

instance
  (ToField a, ToField b, ToField c, ToField d, ToField e, ToField f, ToField g)
  => ToParams (a, b, c, d, e, f, g)

instance
  (ToField a, ToField b, ToField c, ToField d, ToField e, ToField f, ToField g, ToField h)
  => ToParams (a, b, c, d, e, f, g, h)

instance
  (ToField a, ToField b, ToField c, ToField d, ToField e, ToField f, ToField g, ToField h, ToField i)
  => ToParams (a, b, c, d, e, f, g, h, i)

instance
  ( ToField a
  , ToField b
  , ToField c
  , ToField d
  , ToField e
  , ToField f
  , ToField g
  , ToField h
  , ToField i
  , ToField j
  )
  => ToParams (a, b, c, d, e, f, g, h, i, j)

-- | Parameters of a product type, in field order.
class GToParams f where
  gToParams :: f p -> [Param]

instance GToParams U1 where
  gToParams U1 = []

instance GToParams f => GToParams (M1 i c f) where
  gToParams (M1 x) = gToParams x

instance (GToParams f, GToParams g) => GToParams (f :*: g) where
  gToParams (f :*: g) = gToParams f <> gToParams g

instance ToField a => GToParams (K1 i a) where
  gToParams (K1 a) = [toField a]
