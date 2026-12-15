-- |
-- Module      : Database.Poseidon.Oid
-- Copyright   : (c) 2019-2026 Florian Grignon
-- License     : BSD-3-Clause
--
-- Object identifiers of the built-in PostgreSQL types.
--
-- They are fixed: see @pg_type.dat@ in the PostgreSQL sources. Types created
-- with @CREATE TYPE@ or by an extension (enums, PostGIS @geometry@,
-- @citext@...) get an OID at creation time, at or above 'firstNormalOid'.
module Database.Poseidon.Oid
  ( Oid (..)
  , oidNumber
  , isUserDefinedOid
  , firstNormalOid
  , typeName

    -- * Arrays
  , arrayOidOf
  , elementOidOf
  , isArrayOid

    -- * Built-in types

    -- | Each is named after the type: 'int4Oid' is the OID of @int4@.
  , unknownOid
  , boolOid
  , byteaOid
  , charOid
  , nameOid
  , int8Oid
  , int2Oid
  , int4Oid
  , textOid
  , oidOid
  , jsonOid
  , xmlOid
  , float4Oid
  , float8Oid
  , bpcharOid
  , varcharOid
  , dateOid
  , timeOid
  , timestampOid
  , timestamptzOid
  , intervalOid
  , timetzOid
  , numericOid
  , uuidOid
  , jsonbOid
  , inetOid
  , cidrOid
  , recordOid
  , voidOid
  ) where

import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Database.PostgreSQL.LibPQ (Oid (..))

-- | The number of an OID.
oidNumber :: Oid -> Word
oidNumber (Oid n) = fromIntegral n

-- | Types with an OID from here on were created by a user or an extension.
firstNormalOid :: Oid
firstNormalOid = Oid 16384

-- | Whether the type was created by a user or an extension.
isUserDefinedOid :: Oid -> Bool
isUserDefinedOid = (>= firstNormalOid)

unknownOid, boolOid, byteaOid, charOid, nameOid, int8Oid, int2Oid, int4Oid :: Oid
unknownOid = Oid 705
boolOid = Oid 16
byteaOid = Oid 17
charOid = Oid 18
nameOid = Oid 19
int8Oid = Oid 20
int2Oid = Oid 21
int4Oid = Oid 23

textOid, oidOid, jsonOid, xmlOid, float4Oid, float8Oid, bpcharOid, varcharOid :: Oid
textOid = Oid 25
oidOid = Oid 26
jsonOid = Oid 114
xmlOid = Oid 142
float4Oid = Oid 700
float8Oid = Oid 701
bpcharOid = Oid 1042
varcharOid = Oid 1043

dateOid, timeOid, timestampOid, timestamptzOid, intervalOid, timetzOid, numericOid :: Oid
dateOid = Oid 1082
timeOid = Oid 1083
timestampOid = Oid 1114
timestamptzOid = Oid 1184
intervalOid = Oid 1186
timetzOid = Oid 1266
numericOid = Oid 1700

uuidOid, jsonbOid, inetOid, cidrOid, recordOid, voidOid :: Oid
uuidOid = Oid 2950
jsonbOid = Oid 3802
inetOid = Oid 869
cidrOid = Oid 650
recordOid = Oid 2249
voidOid = Oid 2278

-- (type, its name, its array type)
builtins :: [(Oid, Text, Oid)]
builtins =
  [ (boolOid, "bool", Oid 1000)
  , (byteaOid, "bytea", Oid 1001)
  , (charOid, "char", Oid 1002)
  , (nameOid, "name", Oid 1003)
  , (int8Oid, "int8", Oid 1016)
  , (int2Oid, "int2", Oid 1005)
  , (int4Oid, "int4", Oid 1007)
  , (textOid, "text", Oid 1009)
  , (oidOid, "oid", Oid 1028)
  , (jsonOid, "json", Oid 199)
  , (xmlOid, "xml", Oid 143)
  , (float4Oid, "float4", Oid 1021)
  , (float8Oid, "float8", Oid 1022)
  , (bpcharOid, "bpchar", Oid 1014)
  , (varcharOid, "varchar", Oid 1015)
  , (dateOid, "date", Oid 1182)
  , (timeOid, "time", Oid 1183)
  , (timestampOid, "timestamp", Oid 1115)
  , (timestamptzOid, "timestamptz", Oid 1185)
  , (intervalOid, "interval", Oid 1187)
  , (timetzOid, "timetz", Oid 1270)
  , (numericOid, "numeric", Oid 1231)
  , (uuidOid, "uuid", Oid 2951)
  , (jsonbOid, "jsonb", Oid 3807)
  , (inetOid, "inet", Oid 1041)
  , (cidrOid, "cidr", Oid 651)
  , (Oid 829, "macaddr", Oid 1040)
  , (Oid 790, "money", Oid 791)
  , (Oid 1560, "bit", Oid 1561)
  , (Oid 1562, "varbit", Oid 1563)
  , (Oid 3904, "int4range", Oid 3905)
  , (Oid 3926, "int8range", Oid 3927)
  , (Oid 3906, "numrange", Oid 3907)
  , (Oid 3908, "tsrange", Oid 3909)
  , (Oid 3910, "tstzrange", Oid 3911)
  , (Oid 3912, "daterange", Oid 3913)
  , (recordOid, "record", Oid 2287)
  ]

elementToArray :: Map.Map Oid Oid
elementToArray = Map.fromList [(t, a) | (t, _, a) <- builtins]

arrayToElement :: Map.Map Oid Oid
arrayToElement = Map.fromList [(a, t) | (t, _, a) <- builtins]

names :: Map.Map Oid Text
names =
  Map.fromList $
    [(t, n) | (t, n, _) <- builtins]
      <> [(a, "_" <> n) | (_, n, a) <- builtins]
      <> [(unknownOid, "unknown"), (voidOid, "void")]

-- | The name of a built-in type (@int4@, @_text@ for @text[]@...).
typeName :: Oid -> Maybe Text
typeName oid = Map.lookup oid names

-- | The array type of a built-in type.
arrayOidOf :: Oid -> Maybe Oid
arrayOidOf oid = Map.lookup oid elementToArray

-- | The element type of a built-in array type.
elementOidOf :: Oid -> Maybe Oid
elementOidOf oid = Map.lookup oid arrayToElement

-- | Whether the type may be an array: a built-in array type, or a type
-- created by a user or an extension (whose arrays also have such OIDs).
isArrayOid :: Oid -> Bool
isArrayOid oid = Map.member oid arrayToElement || isUserDefinedOid oid
