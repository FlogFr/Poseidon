{-# LANGUAGE DeriveAnyClass #-}

module Integration (spec) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.MVar
import Control.Exception (ErrorCall (..), SomeException, evaluate, throwIO, try)
import Control.Monad (forM, forM_, replicateM_, void, when)
import Data.Aeson qualified as Aeson
import Data.ByteString qualified as BS
import Data.IORef
import Data.Int (Int16, Int32, Int64)
import Data.List (nub, sort)
import Data.Maybe (isJust)
import Data.Scientific (Scientific)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text
import Data.Time
import Data.UUID.Types qualified as UUID
import Data.Vector qualified as Vector
import Database.Poseidon
import Database.Poseidon.FromField (enumField)
import Database.Poseidon.Queries (loadQueries, (!))
import System.Directory (createDirectoryIfMissing, getTemporaryDirectory)
import System.Environment (lookupEnv)
import System.FilePath ((</>))
import System.Process (callCommand)
import System.Timeout (timeout)
import Test.Hspec
import TestUtil (throwsWith)

data Env = Env
  { envSettings :: Settings
  , envDb :: Database
  }

data User = User {id :: Int64, name :: Text, email :: Maybe Text}
  deriving stock (Eq, Show, Generic)
  deriving anyclass (FromRow)

data Mood = Happy | Sad
  deriving stock (Eq, Show)

instance FromField Mood where
  fieldDecoder = enumField $ \case
    "happy" -> Just Happy
    "sad" -> Just Sad
    _ -> Nothing

instance ToField Mood where
  toField = toField . \case
    Happy -> "happy" :: Text
    Sad -> "sad"

data Settings' = Settings' {theme :: Text, size :: Int}
  deriving stock (Eq, Show, Generic)
  deriving anyclass (Aeson.FromJSON, Aeson.ToJSON)

schema :: [Query]
schema =
  [ "DROP SCHEMA IF EXISTS poseidon_tests CASCADE"
  , "CREATE SCHEMA poseidon_tests"
  , "CREATE TYPE poseidon_tests.mood AS ENUM ('happy', 'sad')"
  , "CREATE TABLE poseidon_tests.users (id bigserial PRIMARY KEY, name text NOT NULL, email text UNIQUE)"
  , "CREATE TABLE poseidon_tests.items (id int PRIMARY KEY, label text NOT NULL)"
  , "CREATE TABLE poseidon_tests.points (x int NOT NULL, y int NOT NULL)"
  , "CREATE TABLE poseidon_tests.counter (id int PRIMARY KEY, value int NOT NULL)"
  ]

setup :: Text -> IO Env
setup conninfo = do
  let settings =
        (defaultSettings conninfo)
          { sessionParameters = [("search_path", "poseidon_tests")]
          , poolSize = 4
          , retryPolicy = defaultRetryPolicy {initialDelay = 0.01}
          }
  conn <- connect (defaultSettings conninfo)
  forM_ schema (execute_ conn)
  close conn
  db <- newDatabase settings
  pure (Env settings db)

spec :: Spec
spec = do
  dsn <- runIO (lookupEnv "POSEIDON_TEST_DSN")
  required <- runIO (isJust <$> lookupEnv "POSEIDON_TEST_REQUIRE_DB")
  restartCommand <- runIO (lookupEnv "POSEIDON_TEST_RESTART_CMD")
  case dsn of
    Nothing
      | required -> it "needs a database" (expectationFailure "POSEIDON_TEST_DSN is not set")
      | otherwise -> it "needs a database" (pendingWith "set POSEIDON_TEST_DSN to run the integration tests")
    Just conninfo ->
      beforeAll (setup (Text.pack conninfo)) . afterAll (closeDatabase . envDb) $ do
        roundTrips
        regressions
        mapping
        statements
        batches
        streaming
        copying
        transactions
        cancellation
        pool restartCommand
        errors
        namedQueries

-- | A value sent as a parameter and read back.
roundTrip :: (ToField a, FromField a, Eq a, Show a) => Env -> Query -> a -> Expectation
roundTrip env q value = fetchValue (envDb env) q (Only value) `shouldReturn` value

roundTrips :: SpecWith Env
roundTrips = describe "round trips" $ do
  it "booleans and integers" $ \env -> do
    roundTrip env "SELECT $1" True
    roundTrip env "SELECT $1" (minBound :: Int16)
    roundTrip env "SELECT $1" (maxBound :: Int32)
    roundTrip env "SELECT $1" (minBound :: Int64)
    roundTrip env "SELECT $1" (-42 :: Int)
    roundTrip env "SELECT $1" (123456789012345678901234567890 :: Integer)

  it "floats and numerics" $ \env -> do
    roundTrip env "SELECT $1" (1.5 :: Float)
    roundTrip env "SELECT $1" (-1.0e-300 :: Double)
    roundTrip env "SELECT $1" (12.5 :: Scientific)
    roundTrip env "SELECT $1" (-0.000000000000000000001 :: Scientific)
    roundTrip env "SELECT $1" (98765432109876543210.0123456789 :: Scientific)

  it "text in all its forms" $ \env -> do
    roundTrip env "SELECT $1::text" ("héllo, wörld 🌊" :: Text)
    roundTrip env "SELECT $1::varchar" ("x" :: Text)
    roundTrip env "SELECT $1::text" ("string" :: String)
    roundTrip env "SELECT $1::\"char\"" 'z'
    fetchValue (envDb env) "SELECT length($1)" (Only ("abc" :: Text)) `shouldReturn` (3 :: Int32)
    fetchValue (envDb env) "SELECT $1 || $2" ("a" :: Text, "b" :: Text) `shouldReturn` ("ab" :: Text)

  it "bytes, uuids and json" $ \env -> do
    roundTrip env "SELECT $1" ("\0\1\2\255" :: BS.ByteString)
    roundTrip env "SELECT $1" (UUID.fromWords 0x01234567 0x89abcdef 0x01234567 0x89abcdef)
    roundTrip env "SELECT $1::json" (Aeson.object ["a" Aeson..= [1, 2 :: Int]])
    roundTrip env "SELECT $1::jsonb" (Aeson.object ["b" Aeson..= Aeson.Null])
    roundTrip env "SELECT $1::jsonb" (Json (Settings' "dark" 12))

  it "dates, times and intervals" $ \env -> do
    roundTrip env "SELECT $1" (fromGregorian 2024 2 29)
    roundTrip env "SELECT $1" (TimeOfDay 23 59 59.999999)
    roundTrip env "SELECT $1" (LocalTime (fromGregorian 1970 1 1) (TimeOfDay 0 0 0.5))
    roundTrip env "SELECT $1" (UTCTime (fromGregorian 2038 1 19) 11647.123456)
    roundTrip env "SELECT $1" (CalendarDiffTime 13 (2 * 86400 + 0.25))

  it "arrays" $ \env -> do
    roundTrip env "SELECT $1" (PGArray [1, 2, 3 :: Int32])
    roundTrip env "SELECT $1" (PGArray ([] :: [Text]))
    roundTrip env "SELECT $1" (PGArray [Just ("a" :: Text), Nothing, Just "c"])
    roundTrip env "SELECT $1" (Vector.fromList [fromGregorian 2020 1 1, fromGregorian 2021 1 1])
    fetchValue (envDb env) "SELECT 2 = ANY($1)" (Only (PGArray [1, 2 :: Int])) `shouldReturn` True
    -- integers fit where an int4 is expected
    fetchValue (envDb env) "SELECT substr('abcdef', $1, $2)" (3 :: Int, 2 :: Int64) `shouldReturn` ("cd" :: Text)

  it "NULLs" $ \env -> do
    roundTrip env "SELECT $1::int" (Nothing :: Maybe Int32)
    roundTrip env "SELECT $1::text" (Just ("x" :: Text))
    fetchValue (envDb env) "SELECT $1::text IS NULL" (Only (Nothing :: Maybe Text)) `shouldReturn` True
    (fetchValue (envDb env) "SELECT $1 IS NULL" (Only (Nothing :: Maybe Text)) :: IO Bool) `throwsWith` \e -> sqlState e == "42P18"

  it "enums and other user-defined types" $ \env -> do
    roundTrip env "SELECT $1::mood" Happy
    fetchValue (envDb env) "SELECT 'sad'::mood::text" () `shouldReturn` ("sad" :: Text)
    fetchValue (envDb env) "SELECT $1::text[]::mood[]" (Only (PGArray ["sad" :: Text])) `shouldReturn` PGArray [Sad]

  it "values of any type, raw" $ \env -> do
    RawValue oid bytes <- fetchValue (envDb env) "SELECT 1::int2" ()
    (oid, bytes) `shouldBe` (Oid 21, Just "\0\1")

-- | The bugs of version 0.1, which must not come back.
regressions :: SpecWith Env
regressions = describe "regressions of 0.1" $ do
  it "reads int4, int8 and numeric values correctly" $ \env -> do
    fetchValue (envDb env) "SELECT 28::int" () `shouldReturn` (28 :: Int)
    fetchValue (envDb env) "SELECT 28::bigint" () `shouldReturn` (28 :: Int)
    fetchValue (envDb env) "SELECT 12.5::numeric" () `shouldReturn` (12.5 :: Scientific)

  it "keeps the fractional seconds of timestamps" $ \env -> do
    t <- fetchValue (envDb env) "SELECT '2019-09-28 10:00:00.75+00'::timestamptz" ()
    t `shouldBe` UTCTime (fromGregorian 2019 9 28) 36000.75

  it "refuses NULL in a non-Maybe field instead of returning an empty text" $ \env ->
    (fetchValue (envDb env) "SELECT NULL::text" () :: IO Text) `throwsWith` \(e :: DecodeError) ->
      "unexpected NULL" `Text.isInfixOf` decodeErrorMessage e

  it "decodes empty arrays and NULL elements" $ \env -> do
    fetchValue (envDb env) "SELECT '{}'::text[]" () `shouldReturn` PGArray ([] :: [Text])
    fetchValue (envDb env) "SELECT ARRAY['a', NULL]" () `shouldReturn` PGArray [Just ("a" :: Text), Nothing]

  it "checks column types" $ \env ->
    (fetchValue (envDb env) "SELECT 42" () :: IO Text) `throwsWith` \(e :: DecodeError) ->
      "PostgreSQL type int4 cannot be decoded here" `Text.isInfixOf` decodeErrorMessage e

  it "refuses columns the type does not have" $ \env ->
    (fetchAll (envDb env) "SELECT 1::int8 AS id, 'a' AS name, NULL::text AS email, 2 AS extra" () :: IO [User])
      `throwsWith` \(e :: DecodeError) -> "unexpected column(s) extra" `Text.isInfixOf` decodeErrorMessage e

  it "runs statements that return no rows" $ \env ->
    withConnection (envDb env) $ \conn -> do
      execute_ conn "CREATE TEMP TABLE tmp_regression (x int)" `shouldReturn` 0
      execute conn "INSERT INTO tmp_regression VALUES ($1), ($2)" (1 :: Int32, 2 :: Int32) `shouldReturn` 2

  it "reports server errors with their details" $ \env ->
    execute_ (envDb env) "SELEC 1" `throwsWith` \e ->
      sqlErrorKind e == SyntaxError && sqlPosition e == Just 1 && sqlStatement e == "SELEC 1"

mapping :: SpecWith Env
mapping = describe "mapping rows" $ do
  it "maps records by column name, whatever the order" $ \env -> do
    users <- fetchAll (envDb env) "SELECT 'a@x' AS email, 'Ann' AS name, 1::int8 AS id" ()
    users `shouldBe` [User 1 "Ann" (Just "a@x")]

  it "maps tuples by position" $ \env ->
    fetchAll (envDb env) "SELECT i, i * 2 FROM generate_series(1, 3) AS i" ()
      `shouldReturn` [(1 :: Int32, 2 :: Int32), (2, 4), (3, 6)]

  it "reads one column" $ \env ->
    fetchValues (envDb env) "SELECT i FROM generate_series(1, 3) AS i" () `shouldReturn` [1, 2, 3 :: Int64]

statements :: SpecWith Env
statements = describe "statements" $ do
  it "count the rows they affect" $ \env -> do
    let db = envDb env
    void (execute_ db "TRUNCATE users")
    execute db "INSERT INTO users (name, email) VALUES ($1, $2), ($3, $4)" ("a" :: Text, "a@x" :: Text, "b" :: Text, Nothing :: Maybe Text)
      `shouldReturn` 2
    execute db "UPDATE users SET email = $1 WHERE email IS NULL" (Only ("b@x" :: Text)) `shouldReturn` 1
    execute_ db "DELETE FROM users" `shouldReturn` 2

  it "fetch exactly one row, or at most one" $ \env -> do
    let db = envDb env
    fetchOne db "SELECT 1" () `shouldReturn` Only (1 :: Int32)
    fetchOptional db "SELECT 1 WHERE false" () `shouldReturn` (Nothing :: Maybe (Only Int32))
    (fetchOne db "SELECT 1 WHERE false" () :: IO (Only Int32)) `throwsWith` \case
      NoRows _ -> True
      _ -> False
    (fetchOptional db "SELECT 1 UNION ALL SELECT 2" () :: IO (Maybe (Only Int32))) `throwsWith` \case
      TooManyRows 2 _ -> True
      _ -> False

  it "refuse to fetch from statements without result set" $ \env ->
    withConnection (envDb env) $ \conn ->
      (fetchAll conn "CREATE TEMP TABLE tmp_no_rows (x int)" () :: IO [Only Int32]) `throwsWith` \case
        NoResultSet _ -> True
        _ -> False

  it "accept the empty statement" $ \env ->
    execute_ (envDb env) "" `shouldReturn` 0

batches :: SpecWith Env
batches = describe "executeMany" $ do
  it "inserts many rows in few round trips" $ \env -> do
    let db = envDb env
    void (execute_ db "TRUNCATE items")
    executeMany db "INSERT INTO items (id, label) VALUES ($1, $2)" [(i, Text.pack (show i)) | i <- [1 .. 1000 :: Int32]]
      `shouldReturn` 1000
    fetchValue db "SELECT count(*) FROM items" () `shouldReturn` (1000 :: Int64)

  it "is atomic" $ \env -> do
    let db = envDb env
    void (execute_ db "TRUNCATE items")
    executeMany db "INSERT INTO items (id, label) VALUES ($1, $2)" [(i, "x" :: Text) | i <- [1, 2, 3, 2, 5 :: Int32]]
      `throwsWith` \e -> sqlErrorKind e == UniqueViolation && sqlConstraint e == Just "items_pkey"
    fetchValue db "SELECT count(*) FROM items" () `shouldReturn` (0 :: Int64)

  it "runs in a savepoint inside a transaction" $ \env -> do
    let db = envDb env
    void (execute_ db "TRUNCATE items")
    transaction db $ \conn -> do
      void (execute conn "INSERT INTO items VALUES ($1, $2)" (100 :: Int32, "kept" :: Text))
      r <- try (executeMany conn "INSERT INTO items VALUES ($1, $2)" [(100 :: Int32, "dup" :: Text)])
      either (\(_ :: SqlError) -> pure ()) (const (expectationFailure "no error")) r
      void (execute conn "INSERT INTO items VALUES ($1, $2)" (101 :: Int32, "after" :: Text))
    fetchValues db "SELECT label FROM items ORDER BY id" () `shouldReturn` ["kept", "after" :: Text]

  it "does nothing for no rows" $ \env ->
    executeMany (envDb env) "INSERT INTO items VALUES ($1, $2)" ([] :: [(Int32, Text)]) `shouldReturn` 0

streaming :: SpecWith Env
streaming = describe "foldRows" $ do
  it "folds large results row by row" $ \env ->
    foldRows (envDb env) "SELECT i FROM generate_series(1, 200000) AS i" () 0 (\acc (Only i) -> pure $! acc + i)
      `shouldReturn` (20000100000 :: Int64)

  it "decodes records" $ \env -> do
    names <- newIORef []
    forEachRow (envDb env) "SELECT i::int8 AS id, 'n' || i AS name, NULL::text AS email FROM generate_series(1, 3) AS i" () $
      \(User _ n _) -> modifyIORef names (n :)
    readIORef names `shouldReturn` ["n3", "n2", "n1"]

  it "cancels the query when the step throws, and the connection stays usable" $ \env ->
    withConnection (envDb env) $ \conn -> do
      seen <- newIORef (0 :: Int)
      r <- try $ forEachRow conn "SELECT i FROM generate_series(1, 100000000) AS i" () $ \(Only (i :: Int64)) -> do
        modifyIORef seen (+ 1)
        when (i == 10) $ throwIO (ErrorCall "stop")
      r `shouldBe` Left (ErrorCall "stop")
      readIORef seen `shouldReturn` 10
      fetchValue conn "SELECT 1" () `shouldReturn` (1 :: Int32)

  it "refuses statements on the streaming connection" $ \env ->
    withConnection (envDb env) $ \conn -> do
      forEachRow conn "SELECT 1" () (\(Only (_ :: Int32)) -> void (execute_ conn "SELECT 2"))
        `throwsWith` \(UsageError msg) -> "streaming" `Text.isInfixOf` msg
      fetchValue conn "SELECT 3" () `shouldReturn` (3 :: Int32)

  it "reports errors that happen in the middle of the rows" $ \env -> do
    seen <- newIORef (0 :: Int)
    forEachRow (envDb env) "SELECT 10 / (5 - i) FROM generate_series(1, 10) AS i" () (\(Only (_ :: Int32)) -> modifyIORef seen (+ 1))
      `throwsWith` \e -> sqlState e == "22012"
    readIORef seen `shouldReturn` 4

copying :: SpecWith Env
copying = describe "copyIn" $ do
  it "copies rows" $ \env -> do
    let db = envDb env
    void (execute_ db "TRUNCATE points")
    copyIn db "COPY points (x, y) FROM STDIN (FORMAT csv)" (\send -> forM_ [1 .. 500 :: Int] $ \i -> send (Text.encodeUtf8 (Text.pack (show i <> "," <> show (i * i) <> "\n"))))
      `shouldReturn` 500
    fetchValue db "SELECT sum(y) FROM points" () `shouldReturn` (41791750 :: Int64)

  it "copies nothing when the producer throws" $ \env -> do
    let db = envDb env
    void (execute_ db "TRUNCATE points")
    withConnection db $ \conn -> do
      r <- try (copyIn conn "COPY points (x, y) FROM STDIN (FORMAT csv)" (\send -> send "1,1\n" >> throwIO (ErrorCall "producer failed")))
      r `shouldBe` Left (ErrorCall "producer failed")
      fetchValue conn "SELECT count(*) FROM points" () `shouldReturn` (0 :: Int64)

  it "reports bad data" $ \env ->
    copyIn (envDb env) "COPY points (x, y) FROM STDIN (FORMAT csv)" (\send -> send "1,not a number\n")
      `throwsWith` \e -> sqlErrorKind e == DataException

transactions :: SpecWith Env
transactions = describe "transactions" $ do
  let count db = fetchValue db "SELECT count(*) FROM items" () :: IO Int64
      insert conn i = void (execute conn "INSERT INTO items VALUES ($1, 'x')" (Only (i :: Int32)))
      reset db = void (execute_ db "TRUNCATE items")

  it "commit when the body returns" $ \env -> do
    let db = envDb env
    reset db
    transaction db (\conn -> insert conn 1 >> insert conn 2 >> pure "done") `shouldReturn` ("done" :: Text)
    count db `shouldReturn` 2

  it "roll back when the body throws" $ \env -> do
    let db = envDb env
    reset db
    try (transaction db (\conn -> insert conn 1 >> throwIO (ErrorCall "boom") :: IO ())) `shouldReturn` Left (ErrorCall "boom")
    count db `shouldReturn` 0

  it "nest as savepoints" $ \env -> do
    let db = envDb env
    reset db
    transaction db $ \conn -> do
      insert conn 1
      _ <- try @ErrorCall (transaction conn (\inner -> insert inner 2 >> throwIO (ErrorCall "inner")))
      transaction conn (\inner -> insert inner 3)
    fetchValues db "SELECT id FROM items ORDER BY id" () `shouldReturn` [1, 3 :: Int32]

  it "refuse to commit after an error caught inside" $ \env -> do
    let db = envDb env
    reset db
    transaction db (\conn -> insert conn 1 >> void (try @SqlError (insert conn 1)))
      `throwsWith` \(UsageError msg) -> "rolled back" `Text.isInfixOf` msg
    count db `shouldReturn` 0

  it "can always roll back" $ \env -> do
    let db = envDb env
    reset db
    rollbackAfter db (\conn -> insert conn 1 >> count conn) `shouldReturn` 1
    count db `shouldReturn` 0

  it "set isolation levels and access modes" $ \env -> do
    let db = envDb env
    level <- transactionWith defaultTransactionMode {isolationLevel = Just Serializable} db $ \conn ->
      fetchValue conn "SHOW transaction_isolation" ()
    level `shouldBe` ("serializable" :: Text)
    transactionWith defaultTransactionMode {accessMode = Just ReadOnly} db (\conn -> insert conn 9)
      `throwsWith` \e -> sqlErrorKind e == ReadOnlyTransaction

  it "retry serialization failures with runTransaction" $ \env -> do
    let db = envDb env
    attempts <- newIORef (0 :: Int)
    r <- runTransaction db $ \conn -> do
      n <- atomicModifyIORef' attempts (\n -> (n + 1, n + 1))
      when (n < 3) . void $
        execute_ conn "DO $$ BEGIN RAISE EXCEPTION 'conflict' USING ERRCODE = 'serialization_failure'; END $$"
      pure n
    r `shouldBe` 3

  it "retry real serialization conflicts" $ \env -> do
    let db = envDb env
        serializable = defaultTransactionMode {isolationLevel = Just Serializable}
    void (execute_ db "TRUNCATE counter")
    void (execute_ db "INSERT INTO counter VALUES (1, 0)")
    done <- newEmptyMVar
    forM_ [1 .. 4 :: Int] $ \_ -> forkIO $ do
      r <- try @SqlError . replicateM_ 5 . runTransactionWith serializable db $ \conn -> do
        v <- fetchValue conn "SELECT value FROM counter WHERE id = 1" () :: IO Int32
        threadDelay 1000
        void (execute conn "UPDATE counter SET value = $1 WHERE id = 1" (Only (v + 1)))
      putMVar done r
    results <- forM [1 .. 4 :: Int] (const (takeMVar done))
    let succeeded = length [() | Right () <- results]
    value <- fetchValue db "SELECT value FROM counter WHERE id = 1" () :: IO Int32
    -- every committed increment counts once, none is lost
    fromIntegral value `shouldSatisfy` (>= succeeded * 5)
    fromIntegral value `shouldSatisfy` (<= (20 :: Int))

cancellation :: SpecWith Env
cancellation = describe "timeouts and cancellation" $ do
  it "interrupts a running statement, and the connection stays usable" $ \env ->
    withConnection (envDb env) $ \conn -> do
      start <- getCurrentTime
      r <- timeout 200000 (execute_ conn "SELECT pg_sleep(30)")
      end <- getCurrentTime
      r `shouldBe` Nothing
      diffUTCTime end start `shouldSatisfy` (< 5)
      fetchValue conn "SELECT 1" () `shouldReturn` (1 :: Int32)
      -- not left in a transaction
      transaction conn (\_ -> pure ()) `shouldReturn` ()

  it "interrupts a statement in a transaction, which is rolled back" $ \env -> do
    let db = envDb env
    void (execute_ db "TRUNCATE items")
    r <- timeout 300000 . transaction db $ \conn -> do
      void (execute conn "INSERT INTO items VALUES (1, 'x')" ())
      execute_ conn "SELECT pg_sleep(30)"
    r `shouldBe` Nothing
    fetchValue db "SELECT count(*) FROM items" () `shouldReturn` (0 :: Int64)

  it "applies statement_timeout" $ \env -> do
    conn <- connect (envSettings env) {statementTimeout = Just 0.1}
    execute_ conn "SELECT pg_sleep(5)" `throwsWith` \e -> sqlErrorKind e == QueryCanceled
    fetchValue conn "SELECT 1" () `shouldReturn` (1 :: Int32)
    close conn

pool :: Maybe String -> SpecWith Env
pool restartCommand = describe "pool" $ do
  it "serves many threads with few connections" $ \env -> do
    db <- newDatabase (envSettings env) {poolSize = 3}
    done <- newEmptyMVar
    forM_ [1 .. 50 :: Int] $ \i -> forkIO $ do
      r <- try @SomeException (fetchValue db "SELECT $1::int FROM pg_sleep(0.01)" (Only (fromIntegral i :: Int32)))
      putMVar done r
    results <- forM [1 .. 50 :: Int] (const (takeMVar done))
    sort [v | Right v <- results] `shouldBe` [1 .. 50 :: Int32]
    stats <- databaseStats db
    statsOpened stats `shouldSatisfy` (<= 3)
    statsInUse stats `shouldBe` 0
    closeDatabase db

  it "gives up waiting for a connection after the acquire timeout" $ \env -> do
    db <- newDatabase (envSettings env) {poolSize = 1, acquireTimeout = Just 0.2}
    held <- newEmptyMVar
    release <- newEmptyMVar
    _ <- forkIO . withConnection db $ \_ -> putMVar held () >> takeMVar release
    takeMVar held
    execute_ db "SELECT 1" `throwsWith` \(PoolTimeout t) -> t == 0.2
    putMVar release ()
    closeDatabase db

  it "replaces connections closed by the server" $ \env -> do
    events <- newIORef []
    db <- newDatabase (envSettings env) {poolSize = 2, onEvent = \e -> atomicModifyIORef' events (\es -> (e : es, ()))}
    pids <- forM [1 .. 2 :: Int] (const (withConnection db (pure . backendPid)))
    killed <-
      fetchValue (envDb env) "SELECT count(pg_terminate_backend(pid)) FROM pg_stat_activity WHERE pid = ANY($1)" (Only (PGArray pids))
    killed `shouldBe` (fromIntegral (length (nub pids)) :: Int64)
    threadDelay 100000
    -- the stale connection fails with the server's reason, before running the
    -- statement, which is then retried on a new connection
    replicateM_ 4 (fetchValue db "SELECT 1" () `shouldReturn` (1 :: Int32))
    es <- readIORef events
    length [() | Retrying {} <- es] `shouldSatisfy` (>= 1)
    closeDatabase db

  it "checks connections that have been idle" $ \env -> do
    events <- newIORef []
    db <- newDatabase (envSettings env) {healthCheckAfter = Just 0, onEvent = \e -> atomicModifyIORef' events (\es -> (e : es, ()))}
    pid <- withConnection db (pure . backendPid)
    void (fetchValue (envDb env) "SELECT pg_terminate_backend($1)" (Only pid) :: IO Bool)
    threadDelay 100000
    fetchValue db "SELECT 1" () `shouldReturn` (1 :: Int32)
    es <- readIORef events
    length [() | HealthCheckFailed {} <- es] `shouldBe` 1
    length [() | Retrying {} <- es] `shouldBe` 0
    closeDatabase db

  it "sets the application name and session settings" $ \env -> do
    name <- fetchValue (envDb env) "SHOW application_name" ()
    name `shouldBe` ("poseidon" :: Text)
    path <- fetchValue (envDb env) "SHOW search_path" ()
    path `shouldBe` ("poseidon_tests" :: Text)

  it "reports connection failures" $ \env -> do
    conn <- try (connect (envSettings env) {connectionString = pure "host=127.0.0.1 port=1 connect_timeout=2", connectTimeout = 3})
    case conn of
      Left e -> connectionErrorPhase e `shouldBe` WhileConnecting
      Right c -> close c >> expectationFailure "connected to port 1"

  case restartCommand of
    Nothing -> it "survives a server restart" $ \_ -> pendingWith "set POSEIDON_TEST_RESTART_CMD to run it"
    Just command ->
      it "survives a server restart" $ \env -> do
        db <- newDatabase (envSettings env) {retryPolicy = defaultRetryPolicy {maxAttempts = 30, initialDelay = 0.5, maxDelay = 1}}
        fetchValue db "SELECT 1" () `shouldReturn` (1 :: Int32)
        callCommand command
        fetchValue db "SELECT 2" () `shouldReturn` (2 :: Int32)
        runTransaction db (\conn -> fetchValue conn "SELECT 3" ()) `shouldReturn` (3 :: Int32)
        closeDatabase db

errors :: SpecWith Env
errors = describe "errors" $ do
  it "carry the constraint, table and schema" $ \env -> do
    let db = envDb env
    void (execute_ db "TRUNCATE users")
    void (execute db "INSERT INTO users (name, email) VALUES ('a', $1)" (Only ("dup@x" :: Text)))
    execute db "INSERT INTO users (name, email) VALUES ('b', $1)" (Only ("dup@x" :: Text)) `throwsWith` \e ->
      sqlErrorKind e == UniqueViolation
        && sqlConstraint e == Just "users_email_key"
        && sqlTable e == Just "users"
        && sqlSchema e == Just "poseidon_tests"
        && isJust (sqlDetail e)

  it "come from RAISE with their SQLSTATE and hint" $ \env ->
    execute_ (envDb env) "DO $$ BEGIN RAISE EXCEPTION 'nope' USING ERRCODE = 'P0001', HINT = 'try again'; END $$"
      `throwsWith` \e -> sqlErrorKind e == RaiseException && sqlHint e == Just "try again" && sqlMessage e == "nope"

  it "are not retried when not transient" $ \env -> do
    attempts <- newIORef (0 :: Int)
    runTransaction (envDb env) (\conn -> modifyIORef attempts (+ 1) >> execute_ conn "SELECT 1/0")
      `throwsWith` \e -> sqlErrorKind e == DataException
    readIORef attempts `shouldReturn` 1

namedQueries :: SpecWith Env
namedQueries = describe "named queries" $
  it "load from a directory of .sql files" $ \env -> do
    tmp <- getTemporaryDirectory
    let dir = tmp </> "poseidon-queries"
    createDirectoryIfMissing True dir
    writeFile (dir </> "a.sql") "-- name: double\nSELECT $1::int * 2;\n"
    writeFile (dir </> "b.sql") "-- name: triple\n-- Times three.\nSELECT $1::int * 3\n"
    writeFile (dir </> "ignored.txt") "not sql"
    queries <- loadQueries dir
    fetchValue (envDb env) (queries ! "double") (Only (21 :: Int32)) `shouldReturn` (42 :: Int32)
    fetchValue (envDb env) (queries ! "triple") (Only (2 :: Int32)) `shouldReturn` (6 :: Int32)
    r <- try (evaluate (queries ! "missing"))
    either (\(_ :: PoseidonException) -> pure ()) (const (expectationFailure "found")) r
