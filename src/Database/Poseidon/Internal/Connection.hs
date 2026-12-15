{-# LANGUAGE CPP #-}

-- |
-- Module      : Database.Poseidon.Internal.Connection
-- Copyright   : (c) 2019-2026 Florian Grignon
-- License     : BSD-3-Clause
--
-- Connections and the execution of statements over libpq.
--
-- This module is internal: its API may change in any release.
--
-- Statements are sent asynchronously and their results awaited with the GHC
-- I/O manager, so a thread waiting for the server can be interrupted (by
-- 'System.Timeout.timeout', 'Control.Concurrent.killThread'...). The
-- statement is then cancelled on the server and its results drained, which
-- leaves the connection usable; when that does not complete within a few
-- seconds the connection is marked broken, and the pool closes it.
module Database.Poseidon.Internal.Connection
  ( -- * Connections
    Connection (..)
  , ConnectOptions (..)
  , openConnection
  , closeConnection
  , isHealthy
  , markBroken
  , connectionAge
  , connectionIdleTime

    -- * Executing statements
  , execStatement
  , execCommand
  , rowsAffected
  , streamStatement
  , pipelineStatements
  , copyInStatement

    -- * Transactions
  , IsolationLevel (..)
  , AccessMode (..)
  , TransactionMode (..)
  , defaultTransactionMode
  , withTransactionMode
  , withRollback
  , transactionDepth
  ) where

import Control.Concurrent (ThreadId, forkIO, myThreadId)
import Control.Concurrent.MVar
import Control.Exception
import Control.Monad (foldM, forM, forM_, unless, void, when)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BS8
import Data.IORef
import Data.Int (Int64)
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text
import Data.Text.Encoding.Error qualified as Text
import Data.Time.Clock (NominalDiffTime)
import Data.Word (Word64)
import Database.Poseidon.Error
import Database.Poseidon.ToField (Param, textParam, toLibpqParam)
import Database.Poseidon.Types (Query (..), describeQuery, fromText)
import Database.PostgreSQL.LibPQ qualified as PQ
import Foreign.C.String (CString)
import Foreign.C.Types (CInt (..))
import Foreign.ForeignPtr (ForeignPtr, withForeignPtr)
import Foreign.Ptr (Ptr, nullPtr)
import GHC.Clock (getMonotonicTimeNSec)
import System.Timeout (timeout)
import Unsafe.Coerce (unsafeCoerce)

#if defined(mingw32_HOST_OS)
import Control.Concurrent (threadDelay)
#else
import Control.Concurrent (threadWaitRead, threadWaitWrite)
import System.Posix.Types (Fd)
#endif

-- | A connection to the server.
--
-- It is safe to share between threads: statements are serialized. A
-- transaction is per connection, though: do not run statements from several
-- threads in one transaction.
data Connection = Connection
  { connHandle :: !PQ.Connection
  , connLock :: !(MVar ())
  , connBroken :: !(IORef Bool)
  , connClosed :: !(IORef Bool)
  , connDepth :: !(IORef Int)
  , connStreaming :: !(IORef (Maybe ThreadId))
  , connBackendPid :: !Int
  -- ^ The process ID of the server backend.
  , connServerVersion :: !Int
  -- ^ For instance 180001 for PostgreSQL 18.1.
  , connCreatedAt :: !Word64
  , connLastUsed :: !(IORef Word64)
  }

-- | How to open a connection.
data ConnectOptions = ConnectOptions
  { connectInfo :: !ByteString
  , connectTimeoutAfter :: !NominalDiffTime
  , connectApplicationName :: !(Maybe Text)
  , connectSessionParameters :: ![(Text, Text)]
  }

-- | How long to wait for a cancelled statement to stop, or for its results to
-- arrive, before giving the connection up.
cancelGracePeriod :: Int
cancelGracePeriod = 3000000

-- | Open a connection and apply the session settings.
--
-- Throws 'ConnectionError' ('WhileConnecting') when it cannot.
openConnection :: ConnectOptions -> IO Connection
openConnection opts = mask $ \restore -> do
  h <- PQ.connectStart (connectInfo opts)
  let opened = do
        r <- timeout (micros (connectTimeoutAfter opts)) (pollConnection h)
        case r of
          Just () -> pure ()
          Nothing ->
            throwIO $
              ConnectionError
                ("timed out after " <> Text.pack (show (connectTimeoutAfter opts)) <> " while connecting")
                Nothing
                WhileConnecting
        PQ.disableNoticeReporting h
        conn <- newConnection h
        initSession conn opts
        pure conn
  restore opened `onException` PQ.finish h

micros :: NominalDiffTime -> Int
micros t = max 1 (ceiling (t * 1000000))

pollConnection :: PQ.Connection -> IO ()
#if defined(mingw32_HOST_OS)
-- No waiting on sockets with the I/O manager on Windows: poll with short sleeps.
pollConnection h = loop
  where
    loop = PQ.connectPoll h >>= \case
      PQ.PollingOk -> pure ()
      PQ.PollingFailed -> connectFailure h
      _ -> threadDelay 1000 >> loop
#else
pollConnection h = do
  st <- PQ.status h
  when (st == PQ.ConnectionBad) $ connectFailure h
  waitSocket threadWaitWrite h
  loop
  where
    loop =
      PQ.connectPoll h >>= \case
        PQ.PollingOk -> pure ()
        PQ.PollingFailed -> connectFailure h
        PQ.PollingReading -> waitSocket threadWaitRead h >> loop
        PQ.PollingWriting -> waitSocket threadWaitWrite h >> loop

waitSocket :: (Fd -> IO ()) -> PQ.Connection -> IO ()
waitSocket wait h =
  PQ.socket h >>= \case
    Just fd -> wait fd
    Nothing -> connectFailure h
#endif

connectFailure :: PQ.Connection -> IO a
connectFailure h = do
  msg <- errorMessage h
  throwIO (ConnectionError msg Nothing WhileConnecting)

errorMessage :: PQ.Connection -> IO Text
errorMessage h = do
  m <- PQ.errorMessage h
  pure $ case fmap decode m of
    Just t | not (Text.null t) -> t
    _ -> "unknown libpq error"
  where
    decode = Text.strip . Text.decodeUtf8With Text.lenientDecode

newConnection :: PQ.Connection -> IO Connection
newConnection h = do
  lock <- newMVar ()
  broken <- newIORef False
  closed <- newIORef False
  depth <- newIORef 0
  streaming <- newIORef Nothing
  pid <- PQ.backendPID h
  version <- PQ.serverVersion h
  now <- getMonotonicTimeNSec
  lastUsed <- newIORef now
  pure
    Connection
      { connHandle = h
      , connLock = lock
      , connBroken = broken
      , connClosed = closed
      , connDepth = depth
      , connStreaming = streaming
      , connBackendPid = fromIntegral pid
      , connServerVersion = version
      , connCreatedAt = now
      , connLastUsed = lastUsed
      }

-- Session settings, in one round trip.
initSession :: Connection -> ConnectOptions -> IO ()
initSession conn opts = do
  current <- PQ.parameterStatus (connHandle conn) "application_name"
  let appName = case connectApplicationName opts of
        Just name | maybe True BS.null current -> [("application_name", name)]
        _ -> []
      settings = appName <> connectSessionParameters opts
      calls =
        [ "set_config($" <> Text.pack (show i) <> ", $" <> Text.pack (show (i + 1)) <> ", false)"
        | i <- [1, 3 .. 2 * length settings]
        ]
  unless (null settings) . void $
    execStatement
      conn
      (fromText ("SELECT " <> Text.intercalate ", " calls))
      (concat [[textParam k, textParam v] | (k, v) <- settings])

-- | Close the connection. Further use throws 'UsageError'.
closeConnection :: Connection -> IO ()
closeConnection conn = do
  checkNotStreaming conn
  mask_ . withMVar (connLock conn) $ \() -> do
    closed <- readIORef (connClosed conn)
    unless closed $ do
      writeIORef (connClosed conn) True
      PQ.finish (connHandle conn)

-- | Mark the connection as unusable: the pool closes it when given back.
markBroken :: Connection -> IO ()
markBroken conn = writeIORef (connBroken conn) True

-- | Whether the connection can be reused: open, not broken, and idle (no
-- transaction in progress).
isHealthy :: Connection -> IO Bool
isHealthy conn = do
  closed <- readIORef (connClosed conn)
  broken <- readIORef (connBroken conn)
  if closed || broken
    then pure False
    else do
      st <- PQ.status (connHandle conn)
      tx <- PQ.transactionStatus (connHandle conn)
      depth <- readIORef (connDepth conn)
      pure (st == PQ.ConnectionOk && tx == PQ.TransIdle && depth == 0)

-- | Time since the connection opened.
connectionAge :: Connection -> IO NominalDiffTime
connectionAge conn = elapsedSince (connCreatedAt conn)

-- | Time since the connection last ran a statement.
connectionIdleTime :: Connection -> IO NominalDiffTime
connectionIdleTime conn = readIORef (connLastUsed conn) >>= elapsedSince

elapsedSince :: Word64 -> IO NominalDiffTime
elapsedSince t = do
  now <- getMonotonicTimeNSec
  pure (fromIntegral (now - min now t) / 1000000000)

checkNotStreaming :: Connection -> IO ()
checkNotStreaming conn = do
  tid <- myThreadId
  streaming <- readIORef (connStreaming conn)
  when (streaming == Just tid) $
    throwIO $
      UsageError
        ( "this connection is streaming rows: run other statements on another "
            <> "connection, or after the stream ends"
        )

-- Run an action with exclusive use of the libpq connection.
withHandle :: Connection -> (PQ.Connection -> IO a) -> IO a
withHandle conn action = do
  checkNotStreaming conn
  withMVar (connLock conn) $ \() -> do
    closed <- readIORef (connClosed conn)
    when closed $ throwIO (UsageError "the connection is closed")
    broken <- readIORef (connBroken conn)
    when broken $
      throwIO $
        ConnectionError
          "the connection was lost, or left in an unknown state by an interrupted statement"
          Nothing
          BeforeExecution
    r <- action (connHandle conn)
    getMonotonicTimeNSec >>= writeIORef (connLastUsed conn)
    pure r

-- The connection is lost: mark it broken and describe the error.
connectionLost :: Connection -> ConnectionPhase -> IO ConnectionError
connectionLost conn phase = do
  markBroken conn
  msg <- errorMessage (connHandle conn)
  pure (ConnectionError msg Nothing phase)

-- | Send a statement and wait for its result, in binary format.
--
-- Throws 'SqlError' when the server reports an error, 'ConnectionError' when
-- the connection is lost. Returns a result whose status is @CommandOk@,
-- @TuplesOk@ or @EmptyQuery@.
execStatement :: Connection -> Query -> [Param] -> IO PQ.Result
execStatement conn q params =
  withHandle conn $ \h -> execLocked conn h q params

execLocked :: Connection -> PQ.Connection -> Query -> [Param] -> IO PQ.Result
execLocked conn h q params = mask $ \restore -> do
  sendStatement conn h q params
  r <- restore (collectResults conn h q) `onException` cancelAndDrain conn h
  either throwIO pure r

sendStatement :: Connection -> PQ.Connection -> Query -> [Param] -> IO ()
sendStatement conn h q params = do
  checkStillOpen conn h
  sent <- PQ.sendQueryParams h (queryBytes q) (map toLibpqParam params) PQ.Binary
  unless sent $ do
    st <- PQ.status h
    if st == PQ.ConnectionBad
      then connectionLost conn BeforeExecution >>= throwIO
      else do
        msg <- errorMessage h
        throwIO (UsageError ("cannot send the statement: " <> msg))

-- Read what the server sent while the connection was idle, without
-- blocking: when it closed the connection (a server restart, a terminated
-- backend, an idle timeout), this is known before the statement is sent, so
-- the statement did not run. The second read sees the end of the stream
-- when the first one read the server's last message. Costs two
-- non-blocking reads.
checkStillOpen :: Connection -> PQ.Connection -> IO ()
checkStillOpen conn h = do
  ok <- (&&) <$> PQ.consumeInput h <*> PQ.consumeInput h
  st <- PQ.status h
  unless (ok && st == PQ.ConnectionOk) $
    connectionLost conn BeforeExecution >>= throwIO

-- | Run a statement that returns no rows; returns the number of rows it
-- affected.
execCommand :: Connection -> Query -> [Param] -> IO Int64
execCommand conn q params = execStatement conn q params >>= rowsAffected

-- | The number of rows a result affected or returned.
rowsAffected :: PQ.Result -> IO Int64
rowsAffected res =
  PQ.cmdTuples res >>= \case
    Just n | Just (i, rest) <- BS8.readInt n, BS.null rest -> pure (fromIntegral i)
    _ -> pure 0

-- Read all the results of the statement: the error if there is one, else
-- the last result.
collectResults :: Connection -> PQ.Connection -> Query -> IO (Either SomeException PQ.Result)
collectResults conn h q = go Nothing Nothing
  where
    go lastResult firstError =
      awaitResult conn h >>= \case
        Left lost -> pure (Left (toException lost))
        Right Nothing -> case (firstError, lastResult) of
          (Just e, _) -> pure (Left e)
          (Nothing, Just r) -> pure (Right r)
          (Nothing, Nothing) -> Left . toException <$> connectionLost conn DuringExecution
        Right (Just r) ->
          PQ.resultStatus r >>= \case
            PQ.FatalError -> do
              e <- resultError conn q (isJust lastResult) r
              go lastResult (firstError `orElse` e)
            PQ.CopyIn -> do
              void (PQ.putCopyEnd h (Just "use copyIn to run COPY ... FROM STDIN"))
              go lastResult (firstError `orElse` toException (UsageError "use copyIn to run COPY ... FROM STDIN"))
            PQ.CopyOut -> do
              drainCopyOut h
              go lastResult (firstError `orElse` toException (UsageError "COPY ... TO STDOUT is not supported"))
            PQ.CopyBoth -> do
              markBroken conn
              pure (Left (toException (UsageError "replication protocol is not supported")))
            PQ.BadResponse -> do
              markBroken conn
              msg <- resultMessage r
              pure (Left (toException (ConnectionError ("bad response from the server: " <> msg) Nothing DuringExecution)))
            _ -> go (Just r) firstError
    orElse (Just e) _ = Just e
    orElse Nothing e = Just e

drainCopyOut :: PQ.Connection -> IO ()
drainCopyOut h =
  PQ.getCopyData h False >>= \case
    PQ.CopyOutRow _ -> drainCopyOut h
    _ -> pure ()

resultMessage :: PQ.Result -> IO Text
resultMessage r = maybe "" (Text.strip . decodeText) <$> PQ.resultErrorMessage r

decodeText :: ByteString -> Text
decodeText = Text.decodeUtf8With Text.lenientDecode

-- | The error of a result. A @FATAL@ error, or one that left the connection
-- closed, is a 'ConnectionError'.
--
-- When the server reported why it closed the connection (with a SQLSTATE,
-- such as @57P01@ for a backend terminated by an administrator) before any
-- result of the statement, the statement did not complete, so it did not
-- take effect: its implicit transaction commits only after it completes.
-- The phase is then 'BeforeExecution'.
resultError :: Connection -> Query -> Bool -> PQ.Result -> IO SomeException
resultError conn q statementProgressed r = do
  let field code = fmap decodeText <$> PQ.resultErrorField r code
  state <- field PQ.DiagSqlstate
  severity <- fromMaybe "ERROR" <$> field PQ.DiagSeverity
  message <- field PQ.DiagMessagePrimary
  status <- PQ.status (connHandle conn)
  if status == PQ.ConnectionBad || severity `elem` ["FATAL", "PANIC"]
    then do
      markBroken conn
      msg <- maybe (resultMessage r) pure message
      let phase
            | isJust state && not statementProgressed = BeforeExecution
            | otherwise = DuringExecution
      pure (toException (ConnectionError msg state phase))
    else do
      detail <- field PQ.DiagMessageDetail
      hint <- field PQ.DiagMessageHint
      position <- field PQ.DiagStatementPosition
      extra <- extraFields r
      fallback <- resultMessage r
      pure . toException $
        SqlError
          { sqlState = fromMaybe "" state
          , sqlSeverity = severity
          , sqlMessage = fromMaybe fallback message
          , sqlDetail = detail
          , sqlHint = hint
          , sqlPosition = position >>= readInt
          , sqlSchema = extraSchema extra
          , sqlTable = extraTable extra
          , sqlColumn = extraColumn extra
          , sqlConstraint = extraConstraint extra
          , sqlStatement = describeQuery q
          }
  where
    readInt t = case BS8.readInt (Text.encodeUtf8 t) of
      Just (i, rest) | BS.null rest -> Just i
      _ -> Nothing

data ExtraFields = ExtraFields
  { extraSchema :: Maybe Text
  , extraTable :: Maybe Text
  , extraColumn :: Maybe Text
  , extraConstraint :: Maybe Text
  }

-- The schema, table, column and constraint of an error report are not in
-- the FieldCode type of postgresql-libpq: read them with PQresultErrorField.
foreign import ccall unsafe "libpq-fe.h PQresultErrorField"
  c_PQresultErrorField :: Ptr () -> CInt -> IO CString

extraFields :: PQ.Result -> IO ExtraFields
extraFields r = withForeignPtr (resultPtr r) $ \ptr -> do
  let field :: Char -> IO (Maybe Text)
      field code = do
        cstr <- c_PQresultErrorField ptr (fromIntegral (fromEnum code))
        if cstr == nullPtr
          then pure Nothing
          else Just . decodeText <$> BS.packCString cstr
  ExtraFields <$> field 's' <*> field 't' <*> field 'c' <*> field 'n'
  where
    -- 'PQ.Result' is a newtype of a ForeignPtr whose constructor is not
    -- exported; the bounds on postgresql-libpq pin this representation.
    resultPtr :: PQ.Result -> ForeignPtr ()
    resultPtr = unsafeCoerce

-- | Wait for the next result without blocking other threads.
--
-- 'Left' when the connection is lost (it is then marked broken).
awaitResult :: Connection -> PQ.Connection -> IO (Either ConnectionError (Maybe PQ.Result))
#if defined(mingw32_HOST_OS)
awaitResult _ h = Right <$> PQ.getResult h
#else
awaitResult conn h = loop
  where
    loop = do
      busy <- PQ.isBusy h
      if not busy
        then Right <$> PQ.getResult h
        else
          PQ.socket h >>= \case
            Nothing -> Left <$> connectionLost conn DuringExecution
            Just fd -> do
              threadWaitRead fd
              ok <- PQ.consumeInput h
              if ok then loop else Left <$> connectionLost conn DuringExecution
#endif

-- | The thread was interrupted while the server ran its statement: cancel
-- the statement and drain its results. The connection stays usable when this
-- succeeds within the grace period, else it is marked broken.
cancelAndDrain :: Connection -> PQ.Connection -> IO ()
cancelAndDrain conn h = do
  alreadyBroken <- readIORef (connBroken conn)
  pipeline <- PQ.pipelineStatus h
  markBroken conn
  unless (alreadyBroken || pipeline /= PQ.PipelineOff) $ do
    cancelled <- cancelRunning h
    when cancelled $ do
      drained <- timeout cancelGracePeriod (drainResults conn h)
      when (drained == Just True) $ writeIORef (connBroken conn) False

-- Send a cancel request and wait (bounded) until the server got it, so that
-- it cannot cancel a later statement.
cancelRunning :: PQ.Connection -> IO Bool
cancelRunning h =
  PQ.getCancel h >>= \case
    Nothing -> pure False
    Just c -> do
      done <- newEmptyMVar
      void . forkIO $ PQ.cancel c >>= putMVar done
      r <- timeout cancelGracePeriod (takeMVar done)
      pure (r == Just (Right ()))

-- Read and drop results until the connection is idle. True when it is.
drainResults :: Connection -> PQ.Connection -> IO Bool
drainResults conn h =
  awaitResult conn h >>= \case
    Left _ -> pure False
    Right Nothing -> do
      st <- PQ.status h
      tx <- PQ.transactionStatus h
      pure (st == PQ.ConnectionOk && tx /= PQ.TransActive)
    Right (Just r) ->
      PQ.resultStatus r >>= \case
        PQ.CopyIn -> PQ.putCopyEnd h (Just "cancelled") >> drainResults conn h
        PQ.CopyOut -> drainCopyOut h >> drainResults conn h
        PQ.CopyBoth -> pure False
        _ -> drainResults conn h

-- | Run a statement in single-row mode: the step runs on each row as it
-- arrives. Returns the final state, and whether the statement returned a
-- result set.
--
-- The connection runs nothing else until the stream ends: a statement run
-- on it from the step throws 'UsageError'. When the step throws, the
-- statement is cancelled.
streamStatement
  :: Connection
  -> Query
  -> [Param]
  -> s
  -> (s -> PQ.Result -> PQ.Row -> IO s)
  -> IO (s, Bool)
streamStatement conn q params initial step =
  withHandle conn $ \h -> mask $ \restore -> do
    sendStatement conn h q params
    -- Only fails when not called right after sending: the rows then come
    -- in one result, which the loop handles too.
    void (PQ.setSingleRowMode h)
    tid <- myThreadId
    writeIORef (connStreaming conn) (Just tid)
    let loop acc isQuery firstError =
          awaitResult conn h >>= \case
            Left lost -> pure (Left (toException lost))
            Right Nothing -> pure (maybe (Right (acc, isQuery)) Left firstError)
            Right (Just r) ->
              PQ.resultStatus r >>= \case
                status
                  | status == PQ.SingleTuple || status == PQ.TuplesOk ->
                      if isJust firstError
                        then loop acc True firstError
                        else do
                          PQ.Row n <- PQ.ntuples r
                          acc' <- restore (foldM (\a i -> step a r (PQ.toRow i)) acc [0 .. fromIntegral n - 1 :: Int])
                          loop acc' True firstError
                PQ.FatalError -> do
                  e <- resultError conn q isQuery r
                  loop acc isQuery (Just (fromMaybe e firstError))
                PQ.CopyIn -> do
                  void (PQ.putCopyEnd h (Just "use copyIn to run COPY ... FROM STDIN"))
                  loop acc isQuery (Just (fromMaybe (toException (UsageError "use copyIn to run COPY ... FROM STDIN")) firstError))
                PQ.CopyOut -> do
                  drainCopyOut h
                  loop acc isQuery (Just (fromMaybe (toException (UsageError "COPY ... TO STDOUT is not supported")) firstError))
                _ -> loop acc isQuery firstError
    r <-
      (loop initial False Nothing `onException` cancelAndDrain conn h)
        `finally` writeIORef (connStreaming conn) Nothing
    either throwIO pure r

-- | Run a statement once for each set of parameters, in pipeline mode: the
-- statements are sent in batches without waiting for each result. Returns the
-- number of rows affected in all.
--
-- Stops at the first error, which is thrown once the batch is over. Run it
-- in a transaction to make it atomic.
pipelineStatements :: Connection -> Query -> [[Param]] -> IO Int64
pipelineStatements conn q batches =
  withHandle conn $ \h ->
    sum <$> forM (chunksOf 256 batches) (pipelineChunk conn h q)

chunksOf :: Int -> [a] -> [[a]]
chunksOf _ [] = []
chunksOf n xs = let (a, b) = splitAt n xs in a : chunksOf n b

pipelineChunk :: Connection -> PQ.Connection -> Query -> [[Param]] -> IO Int64
pipelineChunk conn h q chunk = mask $ \restore -> do
  entered <- PQ.enterPipelineMode h
  unless entered $ do
    msg <- errorMessage h
    throwIO (UsageError ("cannot enter pipeline mode: " <> msg))
  -- An interruption leaves the pipeline in an unknown state.
  r <- restore (runPipeline conn h q chunk) `onException` markBroken conn
  case r of
    Left e -> markBroken conn >> throwIO e
    Right (affected, firstError) -> do
      exited <- PQ.exitPipelineMode h
      unless exited $ markBroken conn
      maybe (pure affected) throwIO firstError

runPipeline :: Connection -> PQ.Connection -> Query -> [[Param]] -> IO (Either SomeException (Int64, Maybe SomeException))
runPipeline conn h q chunk = do
  forM_ chunk $ \params -> do
    sent <- PQ.sendQueryParams h (queryBytes q) (map toLibpqParam params) PQ.Binary
    unless sent $ do
      st <- PQ.status h
      if st == PQ.ConnectionBad
        then connectionLost conn DuringExecution >>= throwIO
        else do
          msg <- errorMessage h
          throwIO (UsageError ("cannot send the statement: " <> msg))
  synced <- PQ.pipelineSync h
  unless synced $ connectionLost conn DuringExecution >>= throwIO
  let statement total firstError =
        awaitResult conn h >>= \case
          Left lost -> throwIO lost
          Right Nothing -> pure (total, firstError)
          Right (Just r) ->
            PQ.resultStatus r >>= \case
              PQ.FatalError -> do
                e <- resultError conn q True r
                statement total (Just (fromMaybe e firstError))
              PQ.PipelineAbort -> statement total firstError
              _ -> do
                n <- rowsAffected r
                statement (total + n) firstError
      untilSync =
        awaitResult conn h >>= \case
          Left lost -> throwIO lost
          Right (Just r) -> do
            st <- PQ.resultStatus r
            unless (st == PQ.PipelineSync) untilSync
          Right Nothing -> untilSync
  try $ do
    (total, firstError) <- foldM (\(t, e) _ -> statement t e) (0, Nothing) chunk
    untilSync
    pure (total, firstError)

-- | Run @COPY ... FROM STDIN@: the producer sends the data, in chunks, with
-- the function it is given. Returns the number of rows copied.
--
-- When the producer throws, the @COPY@ is aborted and nothing is copied.
copyInStatement :: Connection -> Query -> ((ByteString -> IO ()) -> IO ()) -> IO Int64
copyInStatement conn q producer =
  withHandle conn $ \h -> mask $ \restore -> do
    sendStatement conn h q []
    first <- awaitResult conn h >>= either throwIO pure
    status <- maybe (pure PQ.EmptyQuery) PQ.resultStatus first
    case (first, status) of
      (Just _, PQ.CopyIn) -> do
        active <- newIORef True
        let send chunk = do
              isActive <- readIORef active
              unless isActive $ throwIO (UsageError "copyIn: the COPY is over")
              PQ.putCopyData h chunk >>= \case
                PQ.CopyInOk -> pure ()
                PQ.CopyInWouldBlock -> throwIO (UsageError "copyIn: the connection is in non-blocking mode")
                PQ.CopyInError -> connectionLost conn DuringExecution >>= throwIO
        produced <- try (restore (producer send))
        writeIORef active False
        case produced of
          Left (e :: SomeException) -> do
            -- abort the COPY: the server answers with an error, dropped here
            aborted <- PQ.putCopyEnd h (Just "aborted by the client")
            if aborted == PQ.CopyInOk
              then do
                markBroken conn
                drained <- timeout cancelGracePeriod (drainResults conn h)
                when (drained == Just True) $ writeIORef (connBroken conn) False
              else markBroken conn
            throwIO e
          Right () -> do
            ended <- PQ.putCopyEnd h Nothing
            when (ended /= PQ.CopyInOk) $ connectionLost conn DuringExecution >>= throwIO
            r <- restore (collectResults conn h q) `onException` cancelAndDrain conn h
            either throwIO rowsAffected r
      _ -> do
        -- not a COPY FROM STDIN, or an error: read what is left
        rest <- collectResults conn h q
        case (first, status) of
          (Just r, PQ.FatalError) -> resultError conn q False r >>= throwIO
          _ -> do
            either throwIO (const (pure ())) rest
            throwIO (UsageError "copyIn runs COPY ... FROM STDIN statements only")

-- | Isolation levels.
data IsolationLevel = ReadCommitted | RepeatableRead | Serializable
  deriving stock (Eq, Ord, Show, Enum, Bounded)

-- | Access modes.
data AccessMode = ReadWrite | ReadOnly
  deriving stock (Eq, Ord, Show, Enum, Bounded)

-- | How a transaction starts. 'Nothing' keeps the server default.
data TransactionMode = TransactionMode
  { isolationLevel :: !(Maybe IsolationLevel)
  , accessMode :: !(Maybe AccessMode)
  , deferrable :: !Bool
  -- ^ Only for @SERIALIZABLE READ ONLY@ transactions.
  }
  deriving stock (Eq, Show)

-- | The server defaults: usually @READ COMMITTED@, @READ WRITE@.
defaultTransactionMode :: TransactionMode
defaultTransactionMode = TransactionMode Nothing Nothing False

beginStatement :: TransactionMode -> Query
beginStatement mode =
  fromText . Text.unwords $
    ["BEGIN"]
      <> maybe [] (\l -> ["ISOLATION LEVEL", isolation l]) (isolationLevel mode)
      <> maybe [] (\a -> [access a]) (accessMode mode)
      <> ["DEFERRABLE" | deferrable mode]
  where
    isolation = \case
      ReadCommitted -> "READ COMMITTED"
      RepeatableRead -> "REPEATABLE READ"
      Serializable -> "SERIALIZABLE"
    access = \case
      ReadWrite -> "READ WRITE"
      ReadOnly -> "READ ONLY"

-- | The number of transactions and savepoints open on the connection by
-- 'withTransactionMode'.
transactionDepth :: Connection -> IO Int
transactionDepth = readIORef . connDepth

-- | Run the action in a transaction: commit when it returns, roll back when
-- it throws. Inside another transaction, it runs in a savepoint instead (and
-- the mode must be 'defaultTransactionMode').
--
-- Throws 'TransactionOutcomeUnknown' when the connection is lost during
-- @COMMIT@. When an error was caught in the action, so that the transaction
-- is aborted, @COMMIT@ is replaced by a rollback and 'UsageError' is thrown.
withTransactionMode :: TransactionMode -> Connection -> IO a -> IO a
withTransactionMode mode = transactionBlock mode False

-- | Run the action in a transaction (or a savepoint) that is always rolled
-- back: for tests, and for dry runs.
withRollback :: Connection -> IO a -> IO a
withRollback = transactionBlock defaultTransactionMode True

transactionBlock :: TransactionMode -> Bool -> Connection -> IO a -> IO a
transactionBlock mode alwaysRollback conn action = do
  depth <- readIORef (connDepth conn)
  if depth == 0
    then topLevel
    else savepoint depth
  where
    run q = void (execStatement conn q [])

    topLevel = mask $ \restore -> do
      tx <- PQ.transactionStatus (connHandle conn)
      when (tx /= PQ.TransIdle) $
        throwIO (UsageError "a transaction is already open on this connection (started without withTransaction)")
      run (beginStatement mode)
      writeIORef (connDepth conn) 1
      r <-
        restore action `onException` do
          quietly (run "ROLLBACK")
          writeIORef (connDepth conn) 0
      (if alwaysRollback then run "ROLLBACK" else commit)
        `finally` writeIORef (connDepth conn) 0
      pure r

    commit = do
      tx <- PQ.transactionStatus (connHandle conn)
      if tx == PQ.TransInError
        then do
          quietly (run "ROLLBACK")
          throwIO $
            UsageError
              ( "the transaction was aborted by an error caught inside it: it was rolled back "
                  <> "(use a nested transaction to recover from an error)"
              )
        else do
          result <- try (execStatement conn "COMMIT" [])
          case result of
            Right r -> do
              tag <- PQ.cmdStatus r
              when (tag == Just "ROLLBACK") $
                throwIO (UsageError "the server rolled the transaction back instead of committing it")
            Left e
              | Just err <- fromException e
              , connectionErrorPhase err == DuringExecution ->
                  throwIO (TransactionOutcomeUnknown (connectionErrorMessage err))
              | otherwise -> throwIO e

    savepoint depth = mask $ \restore -> do
      when (mode /= defaultTransactionMode) $
        throwIO (UsageError "a nested transaction (a savepoint) cannot set the transaction mode")
      let name = "poseidon_savepoint_" <> Text.pack (show depth)
          rollbackTo = run (fromText ("ROLLBACK TO SAVEPOINT " <> name))
          release = run (fromText ("RELEASE SAVEPOINT " <> name))
      run (fromText ("SAVEPOINT " <> name))
      writeIORef (connDepth conn) (depth + 1)
      r <-
        restore action `onException` do
          quietly rollbackTo
          writeIORef (connDepth conn) depth
      (if alwaysRollback then rollbackTo >> release else release)
        `finally` writeIORef (connDepth conn) depth
      pure r

    -- Roll back after an error: a failure there must not hide the error. The
    -- connection is then in an unknown state.
    quietly act =
      try act >>= \case
        Right () -> pure ()
        Left (e :: SomeException) -> do
          markBroken conn
          when (isAsyncException e) $ throwIO e
