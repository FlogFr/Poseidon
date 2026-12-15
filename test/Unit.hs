{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DeriveAnyClass #-}

module Unit (spec) where

import Control.Exception (throwIO, toException, try)
import Data.Aeson qualified as Aeson
import Data.ByteString qualified as BS
import Data.IORef
import Data.Int (Int32, Int64)
import Data.Scientific (Scientific)
import Data.Text (Text)
import Data.Time
import Data.UUID.Types qualified as UUID
import Data.Vector qualified as Vector
import Database.Poseidon
import Database.Poseidon.FromField
import Database.Poseidon.FromRow
import Database.Poseidon.Oid
import Database.Poseidon.Queries
import Database.Poseidon.Retry
import Database.Poseidon.ToField
import Database.PostgreSQL.LibPQ (Format (..))
import PostgreSQL.Binary.Encoding qualified as E
import Test.Hspec
import TestUtil

data User = User {userId :: Int64, name :: Text, email :: Maybe Text}
  deriving stock (Eq, Show, Generic)
  deriving anyclass (FromRow)

data Point = Point Double Double
  deriving stock (Eq, Show, Generic)
  deriving anyclass (FromRow, ToParams)

data Account = Account {accountId :: Int64, accountOwnerName :: Text}
  deriving stock (Eq, Show, Generic)

instance FromRow Account where
  rowDecoder = genericRowDecoder defaultRowOptions {fieldToColumn = snakeCase . drop 7}

data NewUser = NewUser {newName :: Text, newAge :: Int32}
  deriving stock (Generic)
  deriving anyclass (ToParams)

-- | The binary value of a parameter.
bytesOf :: ToField a => a -> Maybe BS.ByteString
bytesOf = paramValue . toField

sqlError :: Text -> SqlError
sqlError code =
  SqlError code "ERROR" "boom" Nothing Nothing Nothing Nothing Nothing Nothing Nothing ""

spec :: Spec
spec = do
  describe "FromField" $ do
    it "decodes every integer type into a wider Haskell integer, keeping the sign" $ do
      decodeAs int2Oid (encodeWith E.int2_int16 (-28)) `shouldBe` Right (-28 :: Int64)
      decodeAs int4Oid (encodeWith E.int4_int32 (-28)) `shouldBe` Right (-28 :: Int64)
      decodeAs int8Oid (encodeWith E.int8_int64 28) `shouldBe` Right (28 :: Int64)
      decodeAs int4Oid (encodeWith E.int4_int32 minBound) `shouldBe` Right (fromIntegral (minBound :: Int32) :: Int)

    it "refuses an integer that may not fit" $
      isLeftWith "int8" (decodeAs int8Oid (encodeWith E.int8_int64 1) :: Either Text Int32)

    it "refuses a column of another type, naming both types" $ do
      isLeftWith "int4 cannot be decoded here, expected text" (decodeAs int4Oid (encodeWith E.int4_int32 42) :: Either Text Text)
      isLeftWith "numeric" (decodeAs numericOid (encodeWith E.numeric 1.5) :: Either Text Double)

    it "refuses NULL unless the type is a Maybe" $ do
      isLeftWith "unexpected NULL" (decodeAs textOid Nothing :: Either Text Text)
      decodeAs textOid Nothing `shouldBe` Right (Nothing :: Maybe Text)
      decodeAs textOid (encodeWith E.text_strict "x") `shouldBe` Right (Just ("x" :: Text))

    it "decodes numeric exactly" $ do
      decodeAs numericOid (encodeWith E.numeric 12.5) `shouldBe` Right (12.5 :: Scientific)
      decodeAs numericOid (encodeWith E.numeric (-123456789.000000001)) `shouldBe` Right (-123456789.000000001 :: Scientific)
      decodeAs numericOid (encodeWith E.numeric 1e30) `shouldBe` Right (10 ^ (30 :: Int) :: Integer)
      isLeftWith "not an integer" (decodeAs numericOid (encodeWith E.numeric 0.5) :: Either Text Integer)

    it "decodes floats" $ do
      decodeAs float4Oid (encodeWith E.float4 1.5) `shouldBe` Right (1.5 :: Double)
      decodeAs float8Oid (encodeWith E.float8 (-2.25)) `shouldBe` Right (-2.25 :: Double)

    it "keeps the sub-second part of timestamps" $ do
      let t = UTCTime (fromGregorian 2024 2 29) 45296.75
      decodeAs timestamptzOid (encodeWith E.timestamptz_int t) `shouldBe` Right t

    it "decodes text, enums and invalid UTF-8" $ do
      decodeAs varcharOid (Just "h\195\169") `shouldBe` Right ("h\233" :: Text)
      decodeAs (Oid 70000) (Just "happy") `shouldBe` Right ("happy" :: Text)
      isLeftWith "invalid UTF-8" (decodeAs textOid (Just "\255") :: Either Text Text)
      decodeField (enumField (\case "on" -> Just True; "off" -> Just False; _ -> Nothing)) (Oid 70000) (Just "off")
        `shouldBe` Right False
      isLeftWith "unknown label" (decodeField (enumField (const (Nothing :: Maybe Bool))) (Oid 70000) (Just "x"))

    it "decodes arrays, empty ones and NULL elements included" $ do
      let int4Array = Oid 1007
          textArray = Oid 1009
      decodeAs int4Array (bytesOf (PGArray [1, -2, 3 :: Int32])) `shouldBe` Right (PGArray [1, -2, 3 :: Int64])
      decodeAs int4Array (bytesOf (PGArray ([] :: [Int32]))) `shouldBe` Right (PGArray ([] :: [Int32]))
      decodeAs int4Array (Just (BS.pack [0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 23])) `shouldBe` Right (PGArray ([] :: [Int32]))
      decodeAs textArray (bytesOf (PGArray [Just ("a" :: Text), Nothing]))
        `shouldBe` Right (Vector.fromList [Just ("a" :: Text), Nothing])
      isLeftWith "array element 2: unexpected NULL" (decodeAs textArray (bytesOf (PGArray [Just ("a" :: Text), Nothing])) :: Either Text (PGArray Text))
      isLeftWith "array elements: PostgreSQL type int4" (decodeAs int4Array (bytesOf (PGArray [1 :: Int32])) :: Either Text (PGArray Text))
      isLeftWith "expected an array" (decodeAs int4Oid (encodeWith E.int4_int32 1) :: Either Text (PGArray Int32))

    it "decodes intervals with months, days and microseconds" $ do
      let interval = CalendarDiffTime 14 (3 * 86400 + 3600.000001)
      decodeAs intervalOid (bytesOf interval) `shouldBe` Right interval

    it "decodes json and jsonb" $ do
      let value = Aeson.object ["a" Aeson..= (1 :: Int)]
      decodeAs jsonOid (Just "{\"a\": 1}") `shouldBe` Right value
      decodeAs jsonbOid (Just "\1{\"a\": 1}") `shouldBe` Right value
      decodeAs jsonbOid (Just "\1[1,2]") `shouldBe` Right (Json [1, 2 :: Int])

    it "decodes uuid, bytea, dates and void" $ do
      let u = UUID.fromWords 1 2 3 4
      decodeAs uuidOid (encodeWith E.uuid u) `shouldBe` Right u
      decodeAs byteaOid (Just "\0\1") `shouldBe` Right ("\0\1" :: BS.ByteString)
      decodeAs dateOid (encodeWith E.date (fromGregorian 1999 12 31)) `shouldBe` Right (fromGregorian 1999 12 31)
      decodeAs voidOid (Just "") `shouldBe` Right ()

  describe "ToField" $ do
    it "sends typed binary values" $ do
      toField (42 :: Int32) `shouldBe` Param int4Oid (encodeWith E.int4_int32 42) Binary
      paramType (toField (1 :: Int)) `shouldBe` int4Oid
      paramType (toField (2 ^ (40 :: Int) :: Int64)) `shouldBe` int8Oid
      paramType (toField (2 ^ (70 :: Int) :: Integer)) `shouldBe` numericOid
      paramType (toField (1.5 :: Scientific)) `shouldBe` numericOid

    it "sends text with a type the server infers" $
      toField ("x" :: Text) `shouldBe` Param (Oid 0) (Just "x") Text

    it "sends NULL" $
      toField (Nothing :: Maybe Int32) `shouldBe` nullParam

    it "sends arrays of the matching array type" $ do
      paramType (toField (PGArray [1 :: Int32])) `shouldBe` Oid 1007
      paramType (toField (Vector.fromList ["a" :: Text])) `shouldBe` Oid 1009
      paramType (toField (PGArray [Just (1 :: Int64), Nothing])) `shouldBe` Oid 1016

    it "orders the parameters of tuples and records" $ do
      toParams (1 :: Int32, "a" :: Text) `shouldBe` [toField (1 :: Int32), toField ("a" :: Text)]
      toParams (NewUser "bob" 7) `shouldBe` [toField ("bob" :: Text), toField (7 :: Int32)]
      toParams (Point 1 2) `shouldBe` [toField (1 :: Double), toField (2 :: Double)]
      toParams () `shouldBe` []

  describe "FromRow" $ do
    let plan :: FromRow a => [(Text, Oid)] -> Either DecodeError (RowGetter a)
        plan cs = planRow rowDecoder "SELECT ..." (columns cs)
        planOk :: forall a. FromRow a => [(Text, Oid)] -> Expectation
        planOk cs = either (expectationFailure . show) (const (pure ())) (plan @a cs)
        planError :: forall a. FromRow a => Text -> [(Text, Oid)] -> Expectation
        planError fragment cs = case plan @a cs of
          Left e -> isLeftWith fragment (Left (decodeErrorMessage e) :: Either Text ())
          Right _ -> expectationFailure "the plan was accepted"

    it "maps record fields to columns by name, in any order" $ do
      planOk @User [("email", textOid), ("name", textOid), ("userId", int8Oid)]
      planOk @User [("userId", int4Oid), ("name", varcharOid), ("email", textOid)]

    it "reports missing, unexpected and duplicate columns" $ do
      planError @User "no such column" [("name", textOid), ("email", textOid)]
      planError @User "unexpected column(s) extra" [("userId", int8Oid), ("name", textOid), ("email", textOid), ("extra", textOid)]
      planError @User "several columns have this name" [("userId", int8Oid), ("name", textOid), ("name", textOid), ("email", textOid)]
      planError @User "name computed columns with AS" [("userId", int8Oid), ("?column?", textOid), ("email", textOid)]

    it "checks the column types before reading any row" $
      planError @User "PostgreSQL type int4 cannot be decoded here, expected text" [("userId", int8Oid), ("name", int4Oid), ("email", textOid)]

    it "maps tuples and unnamed fields by position" $ do
      planOk @(Int64, Text) [("a", int8Oid), ("b", textOid)]
      planOk @Point [("x", float8Oid), ("y", float8Oid)]
      planError @(Int64, Text) "more are expected" [("a", int8Oid)]
      planError @(Only Int64) "unexpected column(s) b" [("a", int8Oid), ("b", int8Oid)]

    it "renames fields with options" $ do
      planOk @Account [("id", int8Oid), ("owner_name", textOid)]
      snakeCase "userName" `shouldBe` "user_name"
      snakeCase "HTTPCode" `shouldBe` "http_code"
      snakeCase "already_snake" `shouldBe` "already_snake"

  describe "Retry" $ do
    let policy = defaultRetryPolicy
        connectionError phase = toException (ConnectionError "lost" Nothing phase)
    it "retries serialization failures, deadlocks and lock timeouts" $ do
      shouldRetry policy SingleStatement 1 (toException (sqlError "40001")) `shouldBe` True
      shouldRetry policy SingleStatement 1 (toException (sqlError "40P01")) `shouldBe` True
      shouldRetry policy TransactionBody 2 (toException (sqlError "55P03")) `shouldBe` True
      shouldRetry policy SingleStatement 1 (toException (sqlError "23505")) `shouldBe` False

    it "stops after the last attempt" $
      shouldRetry policy SingleStatement 3 (toException (sqlError "40001")) `shouldBe` False

    it "retries a lost connection only when nothing may have run" $ do
      shouldRetry policy SingleStatement 1 (connectionError WhileConnecting) `shouldBe` True
      shouldRetry policy SingleStatement 1 (connectionError BeforeExecution) `shouldBe` True
      shouldRetry policy SingleStatement 1 (connectionError DuringExecution) `shouldBe` False
      shouldRetry policy TransactionBody 1 (connectionError DuringExecution) `shouldBe` True
      shouldRetry policy {retryOnConnectionLost = True} SingleStatement 1 (connectionError DuringExecution) `shouldBe` True

    it "never retries an unknown commit outcome, or other errors" $ do
      shouldRetry policy TransactionBody 1 (toException (TransactionOutcomeUnknown "lost")) `shouldBe` False
      shouldRetry policy TransactionBody 1 (toException (userError "boom")) `shouldBe` False

    it "keeps delays within their bounds" $ do
      delays <- mapM (retryDelay policy {initialDelay = 1, maxDelay = 3}) [1, 2, 3, 4, 5]
      all (\d -> d >= 0 && d <= 3) delays `shouldBe` True
      first <- mapM (const (retryDelay policy {initialDelay = 0.1} 1)) [1 .. 50 :: Int]
      all (<= 0.1) first `shouldBe` True

    it "runs the work again until it succeeds" $ do
      attempts <- newIORef (0 :: Int)
      retries <- newIORef (0 :: Int)
      r <- retrying policy {initialDelay = 0.001} SingleStatement (\_ _ _ -> modifyIORef retries (+ 1)) $ do
        n <- atomicModifyIORef' attempts (\n -> (n + 1, n + 1))
        if n < 3 then throwIO (sqlError "40001") else pure n
      r `shouldBe` 3
      readIORef retries `shouldReturn` 2

    it "gives up with the last error" $ do
      attempts <- newIORef (0 :: Int)
      retrying policy {initialDelay = 0.001} SingleStatement (\_ _ _ -> pure ()) (modifyIORef attempts (+ 1) >> throwIO (sqlError "40001"))
        `throwsWith` \e -> sqlState e == "40001"
      readIORef attempts `shouldReturn` 3

  describe "Error" $ do
    it "classifies SQLSTATEs" $ do
      sqlErrorKind (sqlError "23505") `shouldBe` UniqueViolation
      sqlErrorKind (sqlError "23999") `shouldBe` IntegrityViolation
      sqlErrorKind (sqlError "22012") `shouldBe` DataException
      sqlErrorKind (sqlError "XX000") `shouldBe` OtherSqlError
      sqlErrorClass (sqlError "40P01") `shouldBe` "40"

    it "puts every error under PoseidonException" $ do
      r <- try (throwIO (NoRows "SELECT 1"))
      case r of
        Left (PoseidonException _) -> pure ()
        Right () -> expectationFailure "not caught"
      r' <- try (throwIO (sqlError "23505"))
      fmap sqlErrorKind (either Just (const Nothing) r') `shouldBe` Just UniqueViolation

    it "tells transient errors apart" $ do
      isTransient (toException (sqlError "40001")) `shouldBe` True
      isTransient (toException (ConnectionError "x" Nothing DuringExecution)) `shouldBe` True
      isTransient (toException (sqlError "42601")) `shouldBe` False
      isAsyncException (toException (userError "x")) `shouldBe` False

  describe "Queries" $ do
    it "reads names, documentation and statements" $ do
      let file =
            "-- a header comment\n\n\
            \-- name: active_users\n\
            \-- Users seen since a date.\n\
            \-- Second line.\n\
            \SELECT id\n  FROM users\n WHERE seen >= $1;\n\n\
            \-- name: count_users\n\
            \SELECT count(*) FROM users\n"
      case parseQueries "q.sql" file of
        Left e -> expectationFailure (show e)
        Right qs -> do
          queryNames qs `shouldBe` ["active_users", "count_users"]
          lookupQuery "active_users" qs `shouldBe` Just "SELECT id\n  FROM users\n WHERE seen >= $1"
          qs ! "count_users" `shouldBe` "SELECT count(*) FROM users"
          map namedQueryDoc (namedQueries qs) `shouldBe` ["Users seen since a date.\nSecond line.", ""]
          map namedQueryLine (namedQueries qs) `shouldBe` [3, 10]
          lookupQuery "missing" qs `shouldBe` Nothing

    it "reports errors with their line" $ do
      parseQueries "q.sql" "SELECT 1" `shouldBe` Left (QueryFileSyntaxError "q.sql" 1 "SQL before the first \"-- name:\" line")
      parseQueries "q.sql" "-- name: a\nSELECT 1\n-- name: a\nSELECT 2"
        `shouldBe` Left (DuplicateQueryName "a" ("q.sql", 1) ("q.sql", 3))
      parseQueries "q.sql" "-- name: 1bad\nSELECT 1" `shouldSatisfy` either (const True) (const False)
      parseQueries "q.sql" "-- name: empty\n-- only a comment\n" `shouldSatisfy` either (const True) (const False)

  describe "Settings" $
    it "has safe defaults" $ do
      let s = defaultSettings "dbname=x"
      poolSize s `shouldBe` 10
      acquireTimeout s `shouldBe` Just 30
      retryOnConnectionLost (retryPolicy s) `shouldBe` False
