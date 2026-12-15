-- |
-- Module      : Database.Poseidon.Retry
-- Copyright   : (c) 2019-2026 Florian Grignon
-- License     : BSD-3-Clause
--
-- Retrying what is safe to retry.
--
-- An error is retried only when running the work again cannot apply it twice:
--
-- * the connection could not be opened, or was lost before the statement
--   reached the server: nothing ran;
--
-- * a serialization failure, a deadlock or a lock timeout: the server rolled
--   the statement (or the transaction) back;
--
-- * the connection was lost during a transaction body: the server rolls back
--   a transaction whose connection is lost;
--
-- * the connection was lost during a single statement only with
--   'retryOnConnectionLost': the statement may have run, so it must be
--   idempotent;
--
-- * never when the connection was lost during @COMMIT@
--   ('Database.Poseidon.Error.TransactionOutcomeUnknown').
--
-- Delays grow exponentially, with full jitter.
module Database.Poseidon.Retry
  ( RetryPolicy (..)
  , defaultRetryPolicy
  , noRetry
  , RetryContext (..)
  , shouldRetry
  , retryDelay
  , retrying
  ) where

import Control.Concurrent (threadDelay)
import Control.Exception (SomeException, fromException, throwIO, try)
import Data.Bits (shiftR, xor)
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.Time.Clock (NominalDiffTime)
import Data.Word (Word64)
import Database.Poseidon.Error
import GHC.Clock (getMonotonicTimeNSec)
import System.IO.Unsafe (unsafePerformIO)

-- | When and how long to wait before running work again.
data RetryPolicy = RetryPolicy
  { maxAttempts :: !Int
  -- ^ Attempts in all, the first one included. 1 never retries.
  , initialDelay :: !NominalDiffTime
  -- ^ Upper bound of the first delay.
  , maxDelay :: !NominalDiffTime
  -- ^ Upper bound of any delay.
  , backoffMultiplier :: !Double
  -- ^ Growth of the upper bound from one attempt to the next.
  , retryOnConnectionLost :: !Bool
  -- ^ Retry a single statement when the connection was lost while it ran.
  -- Only for idempotent statements.
  }
  deriving stock (Eq, Show)

-- | Three attempts, delays up to 50 ms then 100 ms.
defaultRetryPolicy :: RetryPolicy
defaultRetryPolicy =
  RetryPolicy
    { maxAttempts = 3
    , initialDelay = 0.05
    , maxDelay = 2
    , backoffMultiplier = 2
    , retryOnConnectionLost = False
    }

-- | A single attempt.
noRetry :: RetryPolicy
noRetry = defaultRetryPolicy {maxAttempts = 1}

-- | What failed.
data RetryContext
  = -- | A single statement, outside of a transaction.
    SingleStatement
  | -- | The body of a transaction, before @COMMIT@.
    TransactionBody
  deriving stock (Eq, Show)

-- | Whether the attempt (from 1) that failed with this error should be
-- followed by another.
shouldRetry :: RetryPolicy -> RetryContext -> Int -> SomeException -> Bool
shouldRetry policy context attempt e
  | attempt >= maxAttempts policy = False
  | isAsyncException e = False
  | Just (TransactionOutcomeUnknown _) <- fromException e = False
  | Just err <- fromException e = case connectionErrorPhase err of
      WhileConnecting -> True
      BeforeExecution -> True
      DuringExecution -> context == TransactionBody || retryOnConnectionLost policy
  | Just err <- fromException e =
      sqlErrorKind err `elem` [SerializationFailure, DeadlockDetected, LockNotAvailable]
  | otherwise = False

-- | The delay before the attempt following this one (from 1): random, up to
-- @min maxDelay (initialDelay * backoffMultiplier ^ (attempt - 1))@.
retryDelay :: RetryPolicy -> Int -> IO NominalDiffTime
retryDelay policy attempt = do
  r <- random
  let bound =
        min
          (realToFrac (maxDelay policy) :: Double)
          (realToFrac (initialDelay policy) * backoffMultiplier policy ^^ (attempt - 1))
      fraction = fromIntegral (r `div` 2048) / 9007199254740992 :: Double -- 53 bits
  pure (realToFrac (max 0 bound * fraction))

-- | Run the work, again while 'shouldRetry' says so. The callback sees each
-- error that is retried, with the attempt that failed and the delay.
retrying
  :: RetryPolicy
  -> RetryContext
  -> (Int -> NominalDiffTime -> SomeException -> IO ())
  -> IO a
  -> IO a
retrying policy context onRetry work = go 1
  where
    go attempt =
      try work >>= \case
        Right a -> pure a
        Left e
          | shouldRetry policy context attempt e -> do
              delay <- retryDelay policy attempt
              onRetry attempt delay e
              threadDelay (ceiling (delay * 1000000))
              go (attempt + 1)
          | otherwise -> throwIO e

-- A small generator for jitter: no need for a random library.
randomState :: IORef Word64
randomState = unsafePerformIO (getMonotonicTimeNSec >>= newIORef)
{-# NOINLINE randomState #-}

random :: IO Word64
random = atomicModifyIORef' randomState $ \s ->
  let s' = s * 6364136223846793005 + 1442695040888963407
   in (s', s' `xor` (s' `shiftR` 29))
