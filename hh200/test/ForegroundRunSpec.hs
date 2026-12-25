{-# LANGUAGE OverloadedStrings #-}

-- | A CLI run ('runForeground', what @hh200 script.hhs@ does) is recorded like
-- a dashboard run: its @runs@ row gets a final status and @ended_at@, and its
-- requests are captured. Read back from SQLite.
module ForegroundRunSpec (spec) where

import           Control.Concurrent (forkIO, threadDelay)
import           Control.Monad (forM_, void)
import           Data.List (isPrefixOf, isSuffixOf, sort)
import qualified Data.Text as T
import           GHC.Clock (getMonotonicTime)
import           Network.Wai.Handler.Warp (testWithApplication)
import           Test.Tasty
import           Test.Tasty.HUnit
import qualified Web.Scotty as S

import           Hh200.Database
import           Hh200.Inputs (defaultRunInputs)
import           Hh200.Runner (ForegroundRun (..), runForeground)
import           Support.Env (withSocketPath, withStderrCaptured, withTestDb)
import           Support.Script (compiledAt, loopbackSocket)

spec :: TestTree
spec = testGroup "CLI runs are recorded"
    [ testCase "a passing run is completed, with ended_at and its request captured" $
        withRun $ \port -> do
            (failed, run, reqs) <- foreground port Nothing 1 "GET http://127.0.0.1:PORT/ok\nHTTP 200\n"
            assertBool "no VU failed" (not failed)
            assertEqual "status" "completed" (runStatus run)
            assertEqual "name" "cli.hhs" (runName run)
            assertEqual "script path" "/scripts/cli.hhs" (runScriptPath run)
            assertEnded run
            r <- case reqs of
                [one] -> pure one
                _ -> assertFailure ("expected one request, got " ++ show (length reqs)) >> fail "requests"
            let row = detailRow r
            assertEqual "method" "GET" (requestMethod row)
            assertEqual "url" (T.pack ("http://127.0.0.1:" ++ show port ++ "/ok")) (requestUrl row)
            assertEqual "status code" (Just 200) (requestStatus row)
            assertEqual "response body captured" [Just "fine"]
                [ requestBodyFullContent b | b <- detailBodies r, requestBodyFullDirection b == "response" ]

    , testCase "a failing assertion marks the run failed and still captures the request" $
        withRun $ \port -> do
            (failed, run, reqs) <- foreground port Nothing 1 "GET http://127.0.0.1:PORT/ok\nHTTP 201\n"
            assertBool "a VU failed" failed
            assertEqual "status" "failed" (runStatus run)
            assertEnded run
            assertEqual "the request is captured" [Just 200] (map (requestStatus . detailRow) reqs)

    , testCase "each virtual user's request is captured under its worker id" $
        withRun $ \port -> do
            (_, run, reqs) <- foreground port Nothing 2 "GET http://127.0.0.1:PORT/ok\nHTTP 200\n"
            assertEqual "status" "completed" (runStatus run)
            assertEqual "concurrency" 2 (runConcurrency run)
            assertEqual "worker ids" [Just 0, Just 1] (sort (map (requestWorkerId . detailRow) reqs))

    , testCase "many VUs failing at once: the run fails, and each error is one whole line" $
        -- Before: VUs wrote to stderr a character at a time, so their errors
        -- interleaved, and a VU still printing when a timed run ended wasn't
        -- counted as failed: the run exited 0 as "cancelled".
        -- The port stays held, so that no other process can start answering on it.
        withRun $ \_ -> loopbackSocket $ \_ port -> do
            let nvu = 1000
                expected l = ("error: GET http://127.0.0.1:" ++ show port ++ "/: connection failed:") `isPrefixOf` l
                             && "(Connection refused)" `isSuffixOf` l
            ((failed, run, _), err) <- withStderrCaptured $
                foregroundFor 1 port Nothing nvu "GET http://127.0.0.1:PORT/\nHTTP 200\n"
            assertBool "a VU failed" failed
            assertEqual "status" "failed" (runStatus run)
            let errs = filter ("error:" `isPrefixOf`) (lines err)
            assertEqual ("whole error lines, of " ++ show (length errs) ++ " (others: " ++ show (take 3 (filter (not . expected) (lines err))) ++ ")")
                nvu (length (filter expected errs))

    , testCase "stopping with a request still in flight is cancelled, without waiting for it" $
        withRun $ \port -> do
            t0 <- getMonotonicTime
            (failed, run, _) <- foreground port (Just 300000) 1 "GET http://127.0.0.1:PORT/slow\nHTTP 200\n"
            t1 <- getMonotonicTime
            assertBool "no VU failed" (not failed)
            assertEqual "status" "cancelled" (runStatus run)
            assertEnded run
            assertBool ("returned within the grace period, took " ++ show (t1 - t0) ++ " s")
                (t1 - t0 < 6)
    ]

-- | Parse the script (PORT replaced), run it in the foreground, then read the
-- (only) run and its requests back from the database. @stopAfter@ stops the
-- run that many microseconds after it starts; 'Nothing' lets it end on its own.
foreground :: Int -> Maybe Int -> Int -> String -> IO (Bool, RunRow, [RequestDetail])
foreground = foregroundFor 0

-- | 'foreground' with a @--duration@ in seconds; 0 runs the script once per VU.
foregroundFor :: Int -> Int -> Maybe Int -> Int -> String -> IO (Bool, RunRow, [RequestDetail])
foregroundFor duration port stopAfter nvu src = do
    script <- compiledAt port src
    let onStart stop = forM_ stopAfter $ \micros ->
            void $ forkIO (threadDelay micros >> stop)
    failed <- runForeground onStart ForegroundRun
        { frName = "cli.hhs"
        , frScriptPath = "/scripts/cli.hhs"
        , frSource = T.pack src
        , frInputs = defaultRunInputs
        , frScript = script
        , frNvu = nvu
        , frDuration = duration
        }
    conn <- initDb
    runs <- listRuns conn
    run <- case runs of
        [r] -> pure r
        _ -> assertFailure ("expected one run, got " ++ show (length runs)) >> fail "runs"
    reqs <- either (\e -> assertFailure (T.unpack e) >> fail "requests") pure =<< listRequestsByRun conn (runId run)
    closeDb conn
    pure (failed, run, reqs)

assertEnded :: RunRow -> Assertion
assertEnded run = case runEndedAt run of
    ETStillRunning -> assertFailure "ended_at is still NULL"
    ETHasEnded t -> assertBool "ended_at >= started_at" (t >= runStartedAt run)

-- | A fresh database, a private control socket, and the fixture server.
withRun :: (Int -> IO a) -> IO a
withRun act = withTestDb False $ withSocketPath $ \_ -> testWithApplication (S.scottyApp app) act
  where
    app = do
        S.get "/ok" $ S.text "fine"
        S.get "/slow" $ do
            S.liftIO (threadDelay 10000000)
            S.text "late"
