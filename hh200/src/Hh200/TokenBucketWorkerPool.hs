{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- ??: s/TokenBucketWorkerPool/TokenBucketCourierPool
-- poison pill stops a worker gracefully
-- token bucket specifies capacity and refill rate

module Hh200.TokenBucketWorkerPool
  ( RateLimiter
  , RateLimiterConfig(..)
  , initRateLimiter
  , destroyRateLimiter
  , withRateLimiter
  , waitAndConsumeToken
  , RateLimiterStats(..)
  , getStats
  , courier
  , courierWith
  , RunState(..)
  , summarizeSends
  ) where


import           Control.Concurrent (MVar, putMVar, threadDelay)
import           Control.Concurrent.Async (async, cancel, Async)
import           Control.Concurrent.STM (TVar, STM, atomically, newTVar, readTVar, writeTVar, check, modifyTVar', retry)
import           Control.Exception (bracket, try, SomeException)
import           Control.Monad (forever)

import           Hh200.Types
import           Hh200.Database (RunHealth (..))
import           Hh200.Execution (runScriptMWith, plainException, wasReported, CourierCtx(..), CaptureCtx, Exchange, Reporter (..))
import           Hh200.Inputs (RunInputs (..), seedEnv)
import qualified Hh200.Http as Http


data RunState = Running | Paused | Stopped
    deriving (Eq)

-- | One virtual user: runs the script until @cue@ says stop, or once when the
-- duration is 0. @newMgr@ makes its manager (see 'Http.managerFactory'; share
-- one factory across a run's couriers). Puts 'True' in @done@ if the script
-- failed. Every courier of a run shares one @reporter@.
courier :: Reporter -> Maybe CaptureCtx -> IO Http.Manager -> RunInputs -> Script -> (TVar RunState, Int) -> MVar Bool -> IO ()
courier    reporter    mCapture          newMgr             inputs       script    cueDur                  done =
    courierWith (const (pure ())) reporter mCapture newMgr inputs script cueDur
        >>= putMVar done . either (const True) (const False)

-- | 'courier', returning what ended a failed script, and telling the first
-- argument of every request.
courierWith :: (Exchange -> IO ()) -> Reporter -> Maybe CaptureCtx -> IO Http.Manager -> RunInputs -> Script -> (TVar RunState, Int) -> IO (Either SomeException ())
courierWith observe reporter mCapture newMgr inputs script (cue, dur) = do
    r <- try (newMgr >>= loop)
    case r of
        Left e | not (wasReported e) -> reportError reporter ("error: " <> plainException e)
        _ -> pure ()
    pure r
    where

    loop mgr = do
        stop <- atomically $ readTVar cue
        case stop of
            Stopped -> pure ()
            Paused -> do
                atomically $ do
                    st <- readTVar cue
                    case st of
                        Paused -> retry
                        _ -> pure ()
                loop mgr
            Running -> do
                let courierCtx = CourierCtx { courierName = Just "hh200a", courierCapture = mCapture, courierFiles = riFiles inputs, courierManager = mgr, courierReporter = reporter, courierObserve = observe }  -- ??: freshCourierName
                -- Each iteration starts from the external variables only.
                (runScriptMWith courierCtx) script (seedEnv inputs)
                threadDelay 4000
                case dur of
                    0 -> pure ()
                    _ -> loop mgr

-- | Configuration for the Rate Limiter
data RateLimiterConfig = RateLimiterConfig
  { bucketCapacity :: Int
  , refillRate     :: Int -- ^ Tokens per second
  } deriving (Show, Eq)

-- | Token Bucket Rate Limiter
data RateLimiter = RateLimiter
  { rlTokens      :: TVar Int
  , rlConfig      :: RateLimiterConfig
  , rlConsumed    :: TVar Integer -- ^ Total tokens consumed for monitoring
  , rlRefillAsync :: Async ()
  }

-- | Statistics for monitoring
data RateLimiterStats = RateLimiterStats
  { currentTokens :: Int
  , totalConsumed :: Integer
  , capacity      :: Int
  } deriving (Show, Eq)

-- | Initialize a new rate limiter and start the refill thread.
-- Refills are spread across sub-second intervals for smoother rate limiting.
-- Use 'destroyRateLimiter' or 'withRateLimiter' to ensure the refill thread
-- is cancelled when done.
initRateLimiter :: RateLimiterConfig -> IO RateLimiter
initRateLimiter rlc = do
    tokens <- atomically $ newTVar (bucketCapacity rlc)
    consumed <- atomically $ newTVar 0
    let (intervalUs, tokensPerTick)
          | refillRate rlc >= 10 = (100000, refillRate rlc `div` 10)
          | refillRate rlc > 0   = (1000000 `div` refillRate rlc, 1)
          | otherwise               = (1000000, 0) -- rate=0: no refill
    refillAsync <- async $ forever $ do
        threadDelay intervalUs
        atomically $ do
            current <- readTVar tokens
            let newValue = min (bucketCapacity rlc) (current + tokensPerTick)
            writeTVar tokens newValue
    pure $ RateLimiter tokens rlc consumed refillAsync

-- | Cancel the refill thread. Safe to call multiple times.
destroyRateLimiter :: RateLimiter -> IO ()
destroyRateLimiter = cancel . rlRefillAsync

-- | Bracket-style rate limiter lifecycle.
withRateLimiter :: RateLimiterConfig -> (RateLimiter -> IO a) -> IO a
withRateLimiter rlc = bracket (initRateLimiter rlc) destroyRateLimiter

-- | Consume a token, blocking if unavailable
waitAndConsumeToken :: RateLimiter -> IO ()
waitAndConsumeToken rl = atomically $ do
    current <- readTVar (rlTokens rl)
    check (current > 0)
    writeTVar (rlTokens rl) (current - 1)
    modifyTVar' (rlConsumed rl) (+1)

-- | Get current statistics
getStats :: RateLimiter -> STM RateLimiterStats
getStats rl = do
    tokens <- readTVar (rlTokens rl)
    consumed <- readTVar (rlConsumed rl)
    pure RateLimiterStats
        { currentTokens = tokens
        , totalConsumed = consumed
        , capacity      = bucketCapacity (rlConfig rl)
        }

-- | Judge a generator by its sends, each an (intended, actual) time in
-- milliseconds. Suspect when any send left later than the tolerance (also in
-- milliseconds); a send that left early has no lag.
summarizeSends :: Double -> [(Double, Double)] -> RunHealth
summarizeSends tolerance sends = RunHealth
    { healthSent = length sends
    , healthMaxLagMs = latest
    , healthSuspect = latest > tolerance
    }
  where
    latest = maximum (0 : [ actual - intended | (intended, actual) <- sends ])
