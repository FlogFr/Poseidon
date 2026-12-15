-- |
-- Module      : Database.Poseidon.FromField
-- Copyright   : (c) 2019-2026 Florian Grignon
-- License     : BSD-3-Clause
--
-- Decoding of one column value into a Haskell value.
--
-- Values arrive in the PostgreSQL binary format, with the OID of their type.
-- A 'FieldDecoder' says which PostgreSQL types it accepts, and decoding a
-- column of another type is an error that names both types: an @int4@ is
-- never read as text, and a @numeric@ never silently loses precision.
--
-- @NULL@ is only accepted by 'Maybe' (and 'RawValue').
--
-- = Your own types
--
-- Build a decoder from an existing one:
--
-- @
-- newtype Email = Email Text
--
-- instance 'FromField' Email where
--   fieldDecoder = 'refineField' parseEmail 'fieldDecoder'
-- @
--
-- An enum created with @CREATE TYPE mood AS ENUM (...)@:
--
-- @
-- instance 'FromField' Mood where
--   fieldDecoder = 'enumField' \\case
--     \"happy\" -> Just Happy
--     \"sad\" -> Just Sad
--     _ -> Nothing
-- @
--
-- A type from an extension, from its binary format (the @poseidon-postgis@
-- package does this for PostGIS geometries):
--
-- @
-- instance 'FromField' Geometry where
--   fieldDecoder = 'userTypeField' \"geometry\" parseEwkb
-- @
module Database.Poseidon.FromField
  ( FromField (..)
  , FieldDecoder (..)
  , decodeField
  , typeMismatch

    -- * Building decoders
  , fieldWith
  , binaryField
  , userTypeField
  , enumField
  , nullable
  , refineField
  , arrayField
  , describeOid
  ) where

import Control.Monad (unless, when)
import Data.Aeson qualified as Aeson
import Data.Bits (shiftL, (.|.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BS8
import Data.ByteString.Lazy qualified as LBS
import Data.Int (Int16, Int32, Int64)
import Data.Scientific (Scientific)
import Data.Scientific qualified as Scientific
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
  , utc
  , utcToZonedTime
  )
import Data.UUID.Types (UUID)
import Data.Vector (Vector)
import Data.Vector qualified as Vector
import Data.Word (Word32, Word64)
import Database.Poseidon.Oid
import Database.Poseidon.Types (Json (..), PGArray (..), RawValue (..))
import GHC.Float (castWord32ToFloat, castWord64ToDouble, float2Double)
import PostgreSQL.Binary.Decoding qualified as D

-- | How to decode a column.
data FieldDecoder a = FieldDecoder
  { fieldExpected :: !Text
  -- ^ The PostgreSQL types accepted, for error messages.
  , fieldAccepts :: Oid -> Bool
  -- ^ Whether a column of this type can be decoded.
  , fieldDecode :: Oid -> Maybe ByteString -> Either Text a
  -- ^ Decode a value (in binary format, 'Nothing' for @NULL@) of an
  -- accepted type.
  }

instance Functor FieldDecoder where
  fmap f d = d {fieldDecode = \oid v -> f <$> fieldDecode d oid v}

-- | Types a column can be decoded to.
class FromField a where
  fieldDecoder :: FieldDecoder a

-- | Decode a value: check its type, then decode it.
decodeField :: FieldDecoder a -> Oid -> Maybe ByteString -> Either Text a
decodeField d oid v
  | fieldAccepts d oid = fieldDecode d oid v
  | otherwise = Left (typeMismatch d oid)

-- | The error message for a column of a type the decoder does not accept.
typeMismatch :: FieldDecoder a -> Oid -> Text
typeMismatch d oid =
  "PostgreSQL type " <> describeOid oid <> " cannot be decoded here, expected " <> fieldExpected d

-- | A type for humans: its name when it is built in, else its OID.
describeOid :: Oid -> Text
describeOid oid = case typeName oid of
  Just n -> n
  Nothing -> "with OID " <> Text.pack (show (oidNumber oid))

describeOids :: [Oid] -> Text
describeOids = Text.intercalate " or " . map describeOid

-- | A decoder of non-null values: @NULL@ is an error.
fieldWith
  :: Text
  -- ^ The PostgreSQL types accepted, for error messages.
  -> (Oid -> Bool)
  -- ^ Which types are accepted.
  -> (Oid -> ByteString -> Either Text a)
  -- ^ Decode a value in binary format.
  -> FieldDecoder a
fieldWith expected accepts decode =
  FieldDecoder
    { fieldExpected = expected
    , fieldAccepts = accepts
    , fieldDecode = \oid -> \case
        Nothing -> Left "unexpected NULL (decode to a Maybe for a nullable column)"
        Just bytes -> decode oid bytes
    }

-- | A decoder of the given built-in types, from a @postgresql-binary@
-- decoder.
binaryField :: [Oid] -> D.Value a -> FieldDecoder a
binaryField oids parser =
  fieldWith (describeOids oids) (`elem` oids) (\_ -> D.valueParser parser)

-- | A decoder of a type created by a user or an extension (its OID is not
-- fixed), from its binary format.
userTypeField :: Text -> (ByteString -> Either Text a) -> FieldDecoder a
userTypeField name decode = fieldWith name isUserDefinedOid (const decode)

-- | A decoder of an enum (@CREATE TYPE ... AS ENUM@), or of a text column,
-- from its labels.
enumField :: (Text -> Maybe a) -> FieldDecoder a
enumField fromLabel = refineField decodeLabel textField
  where
    decodeLabel label = case fromLabel label of
      Just a -> Right a
      Nothing -> Left ("unknown label " <> Text.pack (show label))

-- | Accept @NULL@, as 'Nothing'.
nullable :: FieldDecoder a -> FieldDecoder (Maybe a)
nullable d =
  d
    { fieldDecode = \oid -> \case
        Nothing -> Right Nothing
        v -> Just <$> fieldDecode d oid v
    }

-- | Check or convert the decoded value.
refineField :: (a -> Either Text b) -> FieldDecoder a -> FieldDecoder b
refineField f d = d {fieldDecode = \oid v -> fieldDecode d oid v >>= f}

-- | A one-dimensional array, from the decoder of its elements.
--
-- The type of the elements is checked. Use a decoder of 'Maybe' for arrays
-- with @NULL@ elements.
arrayField :: ([a] -> b) -> FieldDecoder a -> FieldDecoder b
arrayField build element =
  fieldWith ("an array of " <> fieldExpected element) isArrayOid $
    \_ bytes -> build <$> parseArray element bytes

parseArray :: forall a. FieldDecoder a -> ByteString -> Either Text [a]
parseArray element input = do
  (dimensions, rest1) <- int32 input
  (_flags, rest2) <- int32 rest1
  (elementType, rest3) <- word32 rest2
  let oid = Oid (fromIntegral elementType)
  unless (fieldAccepts element oid) $
    Left ("array elements: " <> typeMismatch element oid)
  case dimensions of
    0 -> Right []
    1 -> do
      (count, rest4) <- int32 rest3
      (_lowerBound, rest5) <- int32 rest4
      elements oid (fromIntegral count :: Int) rest5 []
    _ ->
      Left
        "multi-dimensional arrays are not supported: unnest them in SQL, \
        \or decode them as JSON with to_json()"
  where
    elements :: Oid -> Int -> ByteString -> [a] -> Either Text [a]
    elements _ 0 rest acc
      | BS.null rest = Right (reverse acc)
      | otherwise = Left "malformed array: trailing bytes"
    elements oid n bytes acc = do
      (len, rest) <- int32 bytes
      value <-
        if len < 0
          then Right Nothing
          else do
            let (v, _) = BS.splitAt (fromIntegral len) rest
            when (BS.length v /= fromIntegral len) $ Left "malformed array: truncated element"
            Right (Just v)
      x <- either (\e -> Left ("array element " <> Text.pack (show (length acc + 1)) <> ": " <> e)) Right $
        fieldDecode element oid value
      elements oid (n - 1) (BS.drop (maybe 0 BS.length value) rest) (x : acc)

    int32 :: ByteString -> Either Text (Int32, ByteString)
    int32 bs = do
      (w, rest) <- word32 bs
      Right (fromIntegral w, rest)

    word32 :: ByteString -> Either Text (Word32, ByteString)
    word32 bs
      | BS.length bs < 4 = Left "malformed array: truncated header"
      | otherwise = Right (fromIntegral (bigEndian (BS.take 4 bs)), BS.drop 4 bs)

bigEndian :: ByteString -> Word64
bigEndian = BS.foldl' (\acc w -> (acc `shiftL` 8) .|. fromIntegral w) 0

-- | Read a big-endian integer of the size of the type.
intOfSize :: Text -> Int -> ByteString -> Either Text Word64
intOfSize name size bytes
  | BS.length bytes == size = Right (bigEndian bytes)
  | otherwise =
      Left ("malformed " <> name <> ": " <> Text.pack (show (BS.length bytes)) <> " bytes")

-- | Any integer type no larger than the target.
decodeInteger :: Oid -> ByteString -> Either Text Int64
decodeInteger oid bytes
  | oid == int2Oid = fromIntegral . (fromIntegral :: Word64 -> Int16) <$> intOfSize "int2" 2 bytes
  | oid == int4Oid = fromIntegral . (fromIntegral :: Word64 -> Int32) <$> intOfSize "int4" 4 bytes
  | otherwise = fromIntegral <$> intOfSize "int8" 8 bytes

integerField :: Num a => [Oid] -> FieldDecoder a
integerField oids =
  fieldWith (describeOids oids) (`elem` oids) (\oid -> fmap fromIntegral . decodeInteger oid)

textOids :: [Oid]
textOids = [textOid, varcharOid, bpcharOid, nameOid, unknownOid, charOid, xmlOid, jsonOid]

-- Text types, plus types created by a user or an extension (enums, citext...),
-- whose binary format is their text.
textField :: FieldDecoder Text
textField =
  fieldWith "text, varchar, bpchar, name, an enum or another textual type" accepts $ \_ bytes ->
    either (const (Left "invalid UTF-8")) Right (Text.decodeUtf8' bytes)
  where
    accepts oid = oid `elem` textOids || isUserDefinedOid oid

instance FromField a => FromField (Maybe a) where
  fieldDecoder = nullable fieldDecoder

instance FromField Bool where
  fieldDecoder = binaryField [boolOid] D.bool

instance FromField Int16 where
  fieldDecoder = integerField [int2Oid]

instance FromField Int32 where
  fieldDecoder = integerField [int2Oid, int4Oid]

instance FromField Int64 where
  fieldDecoder = integerField [int2Oid, int4Oid, int8Oid]

-- | @int2@, @int4@ or @int8@.
instance FromField Int where
  fieldDecoder = integerField [int2Oid, int4Oid, int8Oid]

-- | Integer types, or a @numeric@ without fractional part.
instance FromField Integer where
  fieldDecoder =
    FieldDecoder
      { fieldExpected = "int2, int4, int8 or numeric"
      , fieldAccepts = \oid -> oid `elem` [int2Oid, int4Oid, int8Oid, numericOid]
      , fieldDecode = \oid v ->
          if oid == numericOid
            then fieldDecode (fieldDecoder @Scientific) oid v >>= toInteger'
            else fieldDecode (integerField [oid]) oid v
      }
    where
      toInteger' s = case Scientific.floatingOrInteger s :: Either Double Integer of
        Right i -> Right i
        Left _ -> Left ("the numeric " <> Text.pack (show s) <> " is not an integer")

instance FromField Float where
  fieldDecoder =
    fieldWith "float4" (== float4Oid) $ \_ bytes ->
      castWord32ToFloat . fromIntegral <$> intOfSize "float4" 4 bytes

-- | @float8@ or @float4@. A @numeric@ is refused: decode it to 'Scientific'.
instance FromField Double where
  fieldDecoder =
    fieldWith "float8 or float4" (`elem` [float8Oid, float4Oid]) $ \oid bytes ->
      if oid == float4Oid
        then float2Double . castWord32ToFloat . fromIntegral <$> intOfSize "float4" 4 bytes
        else castWord64ToDouble <$> intOfSize "float8" 8 bytes

-- | @numeric@, or an integer type.
instance FromField Scientific where
  fieldDecoder =
    fieldWith "numeric, int2, int4 or int8" (`elem` [numericOid, int2Oid, int4Oid, int8Oid]) $ \oid bytes ->
      if oid == numericOid
        then D.valueParser D.numeric bytes
        else fromIntegral <$> decodeInteger oid bytes

-- | Textual types (@text@, @varchar@, @bpchar@, @name@...), enums and other
-- types created by a user or an extension that have a textual binary format,
-- such as @citext@.
instance FromField Text where
  fieldDecoder = textField

instance FromField LText.Text where
  fieldDecoder = LText.fromStrict <$> textField

instance FromField String where
  fieldDecoder = Text.unpack <$> textField

-- | A @\"char\"@, or a one-character text.
instance FromField Char where
  fieldDecoder =
    refineField oneChar $
      textField {fieldDecode = \oid v -> if oid == charOid then latin1 <$> nonNull v else fieldDecode textField oid v}
    where
      latin1 = Text.pack . BS8.unpack
      nonNull = maybe (Left "unexpected NULL (decode to a Maybe for a nullable column)") Right
      oneChar t = case Text.uncons t of
        Just (c, rest) | Text.null rest -> Right c
        _ -> Left ("expected one character, got " <> Text.pack (show t))

instance FromField ByteString where
  fieldDecoder = fieldWith "bytea" (== byteaOid) (\_ bytes -> Right bytes)

instance FromField LBS.ByteString where
  fieldDecoder = LBS.fromStrict <$> fieldDecoder

instance FromField UUID where
  fieldDecoder = binaryField [uuidOid] D.uuid

instance FromField Day where
  fieldDecoder = binaryField [dateOid] D.date

instance FromField TimeOfDay where
  fieldDecoder = binaryField [timeOid] D.time_int

-- | @timestamp@ (without time zone).
instance FromField LocalTime where
  fieldDecoder = binaryField [timestampOid] D.timestamp_int

-- | @timestamptz@.
instance FromField UTCTime where
  fieldDecoder = binaryField [timestamptzOid] D.timestamptz_int

-- | @timestamptz@, in UTC (the server does not send the session time zone in
-- binary format).
instance FromField ZonedTime where
  fieldDecoder = utcToZonedTime utc <$> fieldDecoder

-- | @interval@: months, and days and microseconds as a duration (a day is
-- 86400 seconds).
instance FromField CalendarDiffTime where
  fieldDecoder = fieldWith "interval" (== intervalOid) $ \_ bytes ->
    if BS.length bytes /= 16
      then Left "malformed interval"
      else
        let micros = fromIntegral (bigEndian (BS.take 8 bytes)) :: Int64
            days = fromIntegral (bigEndian (BS.take 4 (BS.drop 8 bytes))) :: Int32
            months = fromIntegral (bigEndian (BS.drop 12 bytes)) :: Int32
         in Right
              CalendarDiffTime
                { ctMonths = fromIntegral months
                , ctTime = fromIntegral days * 86400 + fromIntegral micros / 1000000
                }

-- | @json@ or @jsonb@.
instance FromField Aeson.Value where
  fieldDecoder = fieldWith "json or jsonb" (`elem` [jsonOid, jsonbOid]) $ \oid bytes ->
    if oid == jsonbOid then D.valueParser D.jsonb_ast bytes else D.valueParser D.json_ast bytes

-- | @json@ or @jsonb@, through the 'Aeson.FromJSON' instance.
instance Aeson.FromJSON a => FromField (Json a) where
  fieldDecoder = fieldWith "json or jsonb" (`elem` [jsonOid, jsonbOid]) $ \oid bytes -> do
    document <-
      if oid == jsonbOid
        then case BS.uncons bytes of
          Just (1, rest) -> Right rest
          _ -> Left "unsupported jsonb format version"
        else Right bytes
    either (Left . Text.pack) (Right . Json) (Aeson.eitherDecodeStrict' document)

instance FromField a => FromField (PGArray a) where
  fieldDecoder = arrayField PGArray fieldDecoder

instance FromField a => FromField (Vector a) where
  fieldDecoder = arrayField Vector.fromList fieldDecoder

-- | Any type, @NULL@ included: the value as the server sent it.
instance FromField RawValue where
  fieldDecoder =
    FieldDecoder
      { fieldExpected = "any type"
      , fieldAccepts = const True
      , fieldDecode = \oid v -> Right (RawValue oid v)
      }

instance FromField Oid where
  fieldDecoder = fieldWith "oid" (== oidOid) $ \_ bytes ->
    Oid . fromIntegral <$> intOfSize "oid" 4 bytes

-- | @void@, the result of functions such as @pg_sleep@.
instance FromField () where
  fieldDecoder =
    FieldDecoder
      { fieldExpected = "void"
      , fieldAccepts = (== voidOid)
      , fieldDecode = \_ _ -> Right ()
      }
