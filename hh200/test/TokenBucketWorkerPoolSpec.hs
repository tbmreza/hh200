-- | How a load run is paced: the rate limiter never lets more through than its
-- rate, and a virtual user pauses, resumes and stops when told.
module TokenBucketWorkerPoolSpec (spec) where

import           Control.Concurrent
import           Control.Concurrent.STM (atomically, newTVarIO, writeTVar)
import           System.Timeout (timeout)
import           Test.Tasty
import           Test.Tasty.HUnit

import           Hh200.TokenBucketWorkerPool
import qualified Hh200.Http as Http
import           Hh200.Execution (newReporter)
import           Hh200.Inputs (defaultRunInputs)
import           Hh200.Types (mkScript)

spec :: TestTree
spec = testGroup "Token bucket worker pool"
  [ testRateLimiterStartsAtCapacity
  , testRateLimiterBlocksWhenEmpty
  , testRateLimiterRefills
  , testRateLimiterCapsTokens
  , testCourierOneShotCompletes
  , testCourierWaitsWhilePaused
  , testCourierStopsBeforeRunning
  , testCourierLoopStopsOnSignal
  ]

testRateLimiterStartsAtCapacity :: TestTree
testRateLimiterStartsAtCapacity = testCase "rate limiter starts full and records consumption" $
  withRateLimiter (RateLimiterConfig 2 0) $ \rl -> do
    waitAndConsumeToken rl
    stats <- atomically (getStats rl)
    assertEqual "one token remains" 1 (currentTokens stats)
    assertEqual "one token consumed" 1 (totalConsumed stats)
    assertEqual "capacity is retained" 2 (capacity stats)

testRateLimiterBlocksWhenEmpty :: TestTree
testRateLimiterBlocksWhenEmpty =
  testCase "rate limiter blocks after capacity is consumed" $
    withRateLimiter (RateLimiterConfig 1 0) $ \rl -> do
      waitAndConsumeToken rl
      result <- timeout 200000 (waitAndConsumeToken rl)
      assertEqual "second consume remains blocked" Nothing result

testRateLimiterRefills :: TestTree
testRateLimiterRefills =
  testCase "rate limiter refills consumed tokens" $
    withRateLimiter (RateLimiterConfig 1 100) $ \rl -> do
      waitAndConsumeToken rl
      result <- timeout 1000000 (waitAndConsumeToken rl)
      assertEqual "consume succeeds after refill" (Just ()) result

testRateLimiterCapsTokens :: TestTree
testRateLimiterCapsTokens =
  testCase "rate limiter never exceeds bucket capacity" $
    withRateLimiter (RateLimiterConfig 2 100) $ \rl -> do
      threadDelay 50000
      stats <- atomically (getStats rl)
      assertEqual "tokens stay capped" 2 (currentTokens stats)

testCourierOneShotCompletes :: TestTree
testCourierOneShotCompletes = testCase "courier runs one iteration when duration is zero" $ do
    state <- newTVarIO Running
    done <- newEmptyMVar
    reporter <- newReporter
    _ <- forkIO (courier reporter Nothing (Http.newManager Http.defaultTlsOptions) defaultRunInputs (mkScript []) (state, 0) done)
    result <- timeout 1000000 (takeMVar done)
    assertEqual "one-shot courier succeeds" (Just False) result

testCourierWaitsWhilePaused :: TestTree
testCourierWaitsWhilePaused = testCase "courier waits while paused and resumes" $ do
    state <- newTVarIO Paused
    done <- newEmptyMVar
    reporter <- newReporter
    _ <- forkIO (courier reporter Nothing (Http.newManager Http.defaultTlsOptions) defaultRunInputs (mkScript []) (state, 0) done)
    threadDelay 100000
    assertBool "courier remains paused" =<< isEmptyMVar done
    atomically (writeTVar state Running)
    result <- timeout 1000000 (takeMVar done)
    assertEqual "courier completes after resume" (Just False) result

testCourierStopsBeforeRunning :: TestTree
testCourierStopsBeforeRunning = testCase "courier does not run after stop" $ do
    state <- newTVarIO Stopped
    done <- newEmptyMVar
    reporter <- newReporter
    _ <- forkIO (courier reporter Nothing (Http.newManager Http.defaultTlsOptions) defaultRunInputs (mkScript []) (state, 0) done)
    result <- timeout 1000000 (takeMVar done)
    assertEqual "stopped courier reports no failure" (Just False) result

testCourierLoopStopsOnSignal :: TestTree
testCourierLoopStopsOnSignal = testCase "looping courier exits when stopped" $ do
    state <- newTVarIO Running
    done <- newEmptyMVar
    reporter <- newReporter
    _ <- forkIO (courier reporter Nothing (Http.newManager Http.defaultTlsOptions) defaultRunInputs (mkScript []) (state, 1) done)
    threadDelay 100000
    atomically (writeTVar state Stopped)
    result <- timeout 1000000 (takeMVar done)
    assertEqual "loop exits cleanly" (Just False) result
