{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | The dashboard, the MCP server and the load generator working on the same
-- runs. 'McpProtocolSpec' and 'DashboardSpec' check each one alone.
--
-- Three groups:
--
--   * "works today" passes.
--   * "not implemented yet" are real assertions about behaviour hh200 doesn't
--     have; they fail until it does. Most call a function whose body is still
--     'undefined'. Leave them out with
--     @stack test --ta '-p "!/not implemented yet/"'@.
--   * "pending" waits for a decision and asserts nothing.
module InterplaySpec (spec) where

import           Control.Concurrent (threadDelay)
import           Control.Concurrent.MVar (takeMVar)
import           Control.Concurrent.STM (atomically, check, modifyTVar', newTVarIO, readTVar, writeTVar)
import           Control.Exception (bracket, finally)
import           Control.Monad (forM, void)
import           Data.Aeson (Value (..), decode, decodeStrict, object)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import           Data.Int (Int64)
import           Data.Maybe (isJust)
import           Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Vector as V
import qualified Network.HTTP.Client as HC
import           Network.HTTP.Types.Status (statusCode)
import           Network.Socket (Family (AF_UNIX), SockAddr (SockAddrUnix), SocketType (Stream), bind, close, connect, defaultProtocol, socket)
import qualified Network.Socket.ByteString as NBS
import           System.Directory (doesPathExist)
import           System.Timeout (timeout)
import           Test.Tasty
import           Test.Tasty.HUnit

import           Hh200.Control (DashboardEndpoint (..), advertiseDashboard, controlSocketWriter, findDashboard, startControlListener)
import           Hh200.Database (RunHealth (..), RunOrigin (..), closeDb, getRunHealth, getRunOrigin, initDb)
import           Hh200.McpServer (endMcpSession, statusResult)
import           Hh200.Runner (RunRequest (..), startRunFrom, stopRunFrom)
import           Hh200.TokenBucketWorkerPool (summarizeSends)
import           Support.Dashboard (getLbs, postLbs, runReq, withDashboard)
import           Support.Env (withScript, withSocketPath, withTestDb)
import           Support.Mcp (at, callTool, isToolError, toolText, withMcp)
import           Support.Runs (awaitSocket, eventually, loopScript, runStatus, slowLoopScript, startCliRun, withCountingServer)

spec :: TestTree
spec = testGroup "Interplay"
  [ testGroup "works today"
      [ testMcpStopsDashboardRun
      , testPauseHereResumeThere
      , testDashboardStopsCliRun
      , testStaleSocket
      , testSigWithoutRun
      , testMcpSessionEndLeavesRun
      , testStalledSseConsumer
      , testSignalsInOrder
      , testIdleClientDoesNotBlock
      ]
  , testGroup "not implemented yet"
      [ testGroup "finding the dashboard"
          [ testFindNone
          , testFindRunning
          , testFindAfterWithdraw
          , testSecondDashboardRefused
          , testStatusNoDashboard
          , testStatusNamesDashboardAndRun
          ]
      , testGroup "ownership"
          [ testOriginRecorded
          , testMcpRunOnDashboard
          , testStopOwnRun
          , testStopSomeoneElsesRun
          , testSessionEndStopsOwnRun
          ]
      , testGroup "generator self-report"
          [ testSendsOnTime
          , testSendsLate
          , testSendsEarly
          , testHealthyRunNotSuspect
          ]
      , testSseCarriesRun
      ]
  , testGroup "pending"
      [ testSecondRunWhileActive ]
  ]

--------------------------------------------------------------------------------
-- Harness
--------------------------------------------------------------------------------

-- | What every end-to-end test here needs: a socket path and database of its
-- own, a target that counts requests, and a dashboard.
data Stage = Stage
  { sSock    :: FilePath
  , sHits    :: IO Int
  , sTarget  :: Int       -- ^ the target's port
  , sManager :: HC.Manager
  , sPort    :: Int       -- ^ the dashboard's port
  }

withStage :: (Stage -> IO a) -> IO a
withStage act =
    withSocketPath $ \sock -> withTestDb False $ withCountingServer $ \hits target ->
        withDashboard False $ \mgr port -> act (Stage sock hits target mgr port)

apiGet :: Stage -> String -> IO Value
apiGet st path = do
    resp <- getLbs (sManager st) (sPort st) path
    assertEqual ("GET " ++ path) 200 (statusCode (HC.responseStatus resp))
    maybe (assertFailure ("GET " ++ path ++ ": not JSON")) pure (decode (HC.responseBody resp))

-- | Send a control word the way the dashboard page does.
apiSig :: Stage -> BL.ByteString -> IO Int
apiSig st word = statusCode . HC.responseStatus <$> postLbs (sManager st) (sPort st) "/api/sig" word

-- | Start a 30 s, one-VU run the way the dashboard page does, and wait until
-- it can be controlled and has reached the target.
startFromDashboard :: Stage -> FilePath -> IO Int64
startFromDashboard st script = do
    resp <- postLbs (sManager st) (sPort st) "/api/run" (runReq script 1 30)
    rid <- case decode (HC.responseBody resp) >>= at ["id"] of
        Just (Number n) -> pure (truncate n)
        _ -> assertFailure ("POST /api/run: " ++ show (HC.responseBody resp))
    awaitSocket (sSock st)
    awaitRequests st
    pure rid

awaitRequests :: Stage -> IO ()
awaitRequests st = do
    before <- sHits st
    assertBool "the run is sending requests" =<< eventually 5 ((> before) <$> sHits st)

-- | Fail unless the target gets nothing for half a second.
assertQuiet :: Stage -> IO ()
assertQuiet st = do
    threadDelay 300000  -- let in-flight requests land
    before <- sHits st
    threadDelay 500000
    assertEqual "no requests while paused" before =<< sHits st

assertAccepted :: String -> Value -> IO ()
assertAccepted what r = assertBool (what ++ ": " ++ T.unpack (toolText r)) (not (isToolError r))

-- | The run finished as @completed@, long before its 30 s.
assertStopped :: Int64 -> IO ()
assertStopped rid =
    assertBool "the run ends well before its timer" =<< eventually 5 ((== Just "completed") <$> runStatus rid)

-- | Stop whatever run is left, so the database outlives its writer.
stopLeftover :: Stage -> Int64 -> IO ()
stopLeftover st rid = do
    status <- runStatus rid
    if status == Just "running"
        then void (apiSig st "stop") >> void (eventually 5 ((/= Just "running") <$> runStatus rid))
        else pure ()

runId :: Int64 -> Maybe Value
runId = Just . Number . fromIntegral

--------------------------------------------------------------------------------
-- Works today
--------------------------------------------------------------------------------

testMcpStopsDashboardRun :: TestTree
testMcpStopsDashboardRun = testCase "MCP stops a run the dashboard started, and the dashboard shows it" $
    withStage $ \st -> withScript (loopScript (sTarget st)) $ \script -> withMcp $ \c -> do
        rid <- startFromDashboard st script
        live <- apiGet st "/api/runs/live"
        assertEqual "live run" (runId rid) (at ["run", "id"] live)

        assertAccepted "stop" =<< callTool c 1 "stop" (object [])
        assertStopped rid

        ended <- apiGet st "/api/runs/live"
        assertEqual "nothing live" (Just Null) (at ["run"] ended)
        detail <- apiGet st ("/api/runs/" ++ show rid)
        assertEqual "status" (Just (String "completed")) (at ["run", "status"] detail)
        sent <- sHits st
        recorded <- case at ["requests"] detail of
            Just (Array rs) -> pure (V.length rs)
            other -> assertFailure ("requests: " ++ show other)
        assertEqual "every request the target got is recorded" sent recorded

testPauseHereResumeThere :: TestTree
testPauseHereResumeThere = testCase "a run paused over MCP resumes from the dashboard, and the other way round" $
    withStage $ \st -> withScript (loopScript (sTarget st)) $ \script -> withMcp $ \c -> do
        rid <- startFromDashboard st script
        assertAccepted "pause" =<< callTool c 1 "pause" (object [])
        assertQuiet st
        assertEqual "resume from the dashboard" 200 =<< apiSig st "resume"
        awaitRequests st

        assertEqual "pause from the dashboard" 200 =<< apiSig st "pause"
        assertQuiet st
        assertAccepted "resume" =<< callTool c 2 "resume" (object [])
        awaitRequests st

        assertAccepted "stop" =<< callTool c 3 "stop" (object [])
        assertStopped rid

testDashboardStopsCliRun :: TestTree
testDashboardStopsCliRun = testCase "the dashboard shows a CLI run as live, and stops it" $
    withStage $ \st -> withScript (loopScript (sTarget st)) $ \script -> do
        finished <- startCliRun script
        awaitSocket (sSock st)
        awaitRequests st
        live <- apiGet st "/api/runs/live"
        assertEqual "live run's script" (Just (String (T.pack script))) (at ["run", "script_path"] live)
        assertEqual "stop" 200 =<< apiSig st "stop"
        exited <- timeout 5000000 (takeMVar finished)
        assertBool "the CLI run ended" (isJust exited)
        ended <- apiGet st "/api/runs/live"
        assertEqual "nothing live" (Just Null) (at ["run"] ended)

-- | A run that was killed leaves its socket file behind.
testStaleSocket :: TestTree
testStaleSocket = testCase "a dead run's socket file reads as no run, and the next run takes it over" $
    withStage $ \st -> withScript (loopScript (sTarget st)) $ \script -> withMcp $ \c -> do
        s <- socket AF_UNIX Stream defaultProtocol
        bind s (SockAddrUnix (sSock st))
        close s
        assertBool "the file is left behind" =<< doesPathExist (sSock st)

        r <- callTool c 1 "stop" (object [])
        assertBool "tool error" (isToolError r)
        assertBool ("explains: " ++ T.unpack (toolText r)) ("no hh200 run is listening" `T.isInfixOf` toolText r)

        rid <- startFromDashboard st script
        assertAccepted "stop" =<< callTool c 2 "stop" (object [])
        assertStopped rid

testSigWithoutRun :: TestTree
testSigWithoutRun = testCase "a dashboard signal with no run is an error, and the dashboard keeps serving" $
    withStage $ \st -> do
        code <- apiSig st "pause"
        assertBool ("an error status, got " ++ show code) (code >= 400)
        void (apiGet st "/api/runs")

testMcpSessionEndLeavesRun :: TestTree
testMcpSessionEndLeavesRun = testCase "a dashboard run outlives an MCP session, and the next session controls it" $
    withStage $ \st -> withScript (loopScript (sTarget st)) $ \script -> do
        rid <- startFromDashboard st script
        withMcp $ \c -> do
            assertAccepted "pause" =<< callTool c 1 "pause" (object [])
            assertQuiet st
            assertAccepted "resume" =<< callTool c 2 "resume" (object [])
        threadDelay 300000
        awaitRequests st
        assertEqual "still running" (Just "running") =<< runStatus rid
        withMcp $ \c -> assertAccepted "stop" =<< callTool c 1 "stop" (object [])
        assertStopped rid

-- | Consumers that open @/api/sse@ and never read. Today the stream carries
-- nothing from the run; this has to keep passing once it does.
testStalledSseConsumer :: TestTree
testStalledSseConsumer = testCase "dashboard tabs that stop reading don't hold up the generator" $
    withStage $ \st -> withScript (loopScript (sTarget st)) $ \script -> withMcp $ \c -> do
        req <- HC.parseRequest ("http://127.0.0.1:" ++ show (sPort st) ++ "/api/sse")
        let stalled = HC.withResponse req (sManager st) . const
        stalled $ stalled $ stalled $ do
            rid <- startFromDashboard st script
            before <- sHits st
            assertBool "the generator keeps going" =<< eventually 10 ((>= before + 100) <$> sHits st)
            assertAccepted "stop" =<< callTool c 1 "stop" (object [])
            assertStopped rid

-- | A quick pause and resume must not leave the run paused. The writers return
-- "ok" once the bytes are sent, so they couldn't tell.
testSignalsInOrder :: TestTree
testSignalsInOrder = testCase "signals sent one after the other are applied in that order" $
    withSocketPath $ \sock -> do
        got <- newTVarIO []
        listening <- startControlListener sock (\msg -> atomically (modifyTVar' got (msg :)))
        stopListening <- either (assertFailure . T.unpack) pure listening
        -- A pair at a time, so the listen backlog never fills up.
        swapped <- flip finally stopListening $ forM [1 .. 1000 :: Int] $ \_ -> do
            atomically (writeTVar got [])
            controlSocketWriter sock "pause"
            controlSocketWriter sock "resume"
            applied <- timeout 5000000 $ atomically $ do
                msgs <- readTVar got
                check (length msgs == 2)
                pure (reverse msgs)
            maybe (assertFailure "a signal was lost") (pure . (/= ["pause", "resume"])) applied
        assertEqual "pairs applied the wrong way round" 0 (length (filter id swapped))

-- | A client that connects and says nothing (@nc -U@ waiting for input) must
-- not keep a stop from getting through, and still gets its own say later.
testIdleClientDoesNotBlock :: TestTree
testIdleClientDoesNotBlock = testCase "an idle control client doesn't block a stop" $
    withSocketPath $ \sock -> do
        got <- newTVarIO []
        listening <- startControlListener sock (\msg -> atomically (modifyTVar' got (msg :)))
        stopListening <- either (assertFailure . T.unpack) pure listening
        let awaitMsgs want = timeout 5000000 $ atomically $ readTVar got >>= check . (== want) . reverse
        flip finally stopListening $
            bracket (socket AF_UNIX Stream defaultProtocol) close $ \idle -> do
                connect idle (SockAddrUnix sock)
                controlSocketWriter sock "stop"
                assertEqual "stop handled while the other client idles" (Just ()) =<< awaitMsgs ["stop"]
                NBS.sendAll idle "resume"
                close idle
                assertEqual "the idle client's own message" (Just ()) =<< awaitMsgs ["stop", "resume"]

--------------------------------------------------------------------------------
-- Not implemented yet: finding the dashboard
--------------------------------------------------------------------------------

here :: Stage -> DashboardEndpoint
here st = DashboardEndpoint { endpointPort = sPort st, endpointVersion = "0.0.1" }

-- | Advertise a dashboard for the duration of the action.
advertised :: DashboardEndpoint -> IO a -> IO a
advertised e act = bracket (advertiseDashboard e >>= either refused pure) id (const act)
  where refused why = assertFailure ("advertiseDashboard: " ++ T.unpack why)

testFindNone :: TestTree
testFindNone = testCase "no dashboard: nothing is found, and that isn't an error" $
    withSocketPath $ \_ -> assertEqual "found" Nothing =<< findDashboard

testFindRunning :: TestTree
testFindRunning = testCase "a running dashboard is found, at a port that answers" $
    withStage $ \st -> advertised (here st) $ do
        found <- findDashboard
        assertEqual "found" (Just (here st)) found
        void (apiGet st { sPort = maybe 0 endpointPort found } "/api/runs")

testFindAfterWithdraw :: TestTree
testFindAfterWithdraw = testCase "a dashboard that has gone is not found" $
    withStage $ \st -> do
        advertised (here st) (pure ())
        assertEqual "found" Nothing =<< findDashboard

testSecondDashboardRefused :: TestTree
testSecondDashboardRefused = testCase "a second dashboard doesn't displace the first" $
    withStage $ \st -> advertised (here st) $ do
        second <- advertiseDashboard (here st) { endpointPort = 1 }
        either (const (pure ())) (\withdraw -> withdraw >> assertFailure "the second was accepted") second
        assertEqual "found" (Just (here st)) =<< findDashboard

testStatusNoDashboard :: TestTree
testStatusNoDashboard = testCase "status says so when there is neither dashboard nor run" $
    withSocketPath $ \_ -> withTestDb False $ do
        s <- statusResult
        assertEqual "dashboard" (Just Null) (at ["dashboard"] s)
        assertEqual "run" (Just Null) (at ["run"] s)

testStatusNamesDashboardAndRun :: TestTree
testStatusNamesDashboardAndRun = testCase "status names the dashboard it is attached to and the live run" $
    withStage $ \st -> withScript (loopScript (sTarget st)) $ \script -> advertised (here st) $ do
        rid <- startFromDashboard st script
        flip finally (stopLeftover st rid) $ do
            s <- statusResult
            assertEqual "dashboard" (Just (String ("http://localhost:" <> T.pack (show (sPort st))))) (at ["dashboard"] s)
            assertEqual "run id" (runId rid) (at ["run", "id"] s)
            assertEqual "origin" (Just (String "dashboard")) (at ["run", "origin"] s)

--------------------------------------------------------------------------------
-- Not implemented yet: ownership
--------------------------------------------------------------------------------

agent :: RunOrigin
agent = OriginMcp "session-1"

request :: Text -> FilePath -> RunRequest
request name script = RunRequest name (T.pack script) 1 30 0

-- | Run the action on a live 30 s run with this origin, then stop the run.
withRunFrom :: Stage -> RunOrigin -> (Int64 -> IO a) -> IO a
withRunFrom st origin act = withScript (loopScript (sTarget st)) $ \script -> do
    started <- startRunFrom origin (request "interplay" script)
    rid <- either (\e -> assertFailure ("startRunFrom: " ++ show e)) pure started
    flip finally (stopLeftover st rid) $ do
        awaitSocket (sSock st)
        awaitRequests st
        act rid

testOriginRecorded :: TestTree
testOriginRecorded = testCase "a run remembers which interface started it" $
    withStage $ \st -> withRunFrom st agent $ \rid -> do
        origin <- bracket initDb closeDb (`getRunOrigin` rid)
        assertEqual "origin" (Right agent) origin

testMcpRunOnDashboard :: TestTree
testMcpRunOnDashboard = testCase "a run the agent starts is live on the dashboard, marked as the agent's" $
    withStage $ \st -> withRunFrom st agent $ \rid -> do
        live <- apiGet st "/api/runs/live"
        assertEqual "live run" (runId rid) (at ["run", "id"] live)
        assertEqual "origin" (Just (String "mcp")) (at ["run", "origin"] live)

testStopOwnRun :: TestTree
testStopOwnRun = testCase "the agent stops its own run" $
    withStage $ \st -> withRunFrom st agent $ \rid -> do
        assertEqual "stop" (Right ()) =<< stopRunFrom agent rid
        assertStopped rid

testStopSomeoneElsesRun :: TestTree
testStopSomeoneElsesRun = testCase "the agent can't stop a run the dashboard started" $
    withStage $ \st -> withRunFrom st OriginDashboard $ \rid -> do
        stopped <- stopRunFrom agent rid
        assertBool "refused" (either (const True) (const False) stopped)
        awaitRequests st
        assertEqual "still running" (Just "running") =<< runStatus rid

testSessionEndStopsOwnRun :: TestTree
testSessionEndStopsOwnRun = testCase "when the agent's session ends its run stops, and the dashboard stays up" $
    withStage $ \st -> withRunFrom st agent $ \rid -> do
        endMcpSession "another-session"
        awaitRequests st
        assertEqual "not stopped by another session's end" (Just "running") =<< runStatus rid
        endMcpSession "session-1"
        assertStopped rid
        void (apiGet st "/api/runs")

--------------------------------------------------------------------------------
-- Not implemented yet: generator self-report
--------------------------------------------------------------------------------

testSendsOnTime :: TestTree
testSendsOnTime = testCase "sends within the tolerance are not suspect" $
    summarizeSends 5 [(0, 0), (10, 12), (20, 25)] @?= RunHealth 3 5 False

-- | The sends around a 200 ms stall, as in coordinated omission: the target
-- never saw the wait, so only the intended times show it.
testSendsLate :: TestTree
testSendsLate = testCase "a generator stall makes the run suspect, with its longest lag" $
    summarizeSends 5 [(0, 0), (10, 210), (20, 211), (30, 212), (240, 240)] @?= RunHealth 5 200 True

testSendsEarly :: TestTree
testSendsEarly = testCase "an early send has no lag, nor has an empty run" $ do
    summarizeSends 5 [(10, 8)] @?= RunHealth 1 0 False
    summarizeSends 5 [] @?= RunHealth 0 0 False

testHealthyRunNotSuspect :: TestTree
testHealthyRunNotSuspect = testCase "a run reports its sends, and an unhurried one isn't suspect" $
    withStage $ \st -> withScript (slowLoopScript (sTarget st)) $ \script -> do
        resp <- postLbs (sManager st) (sPort st) "/api/run" (runReq script 1 1)
        rid <- case decode (HC.responseBody resp) >>= at ["id"] of
            Just (Number n) -> pure (truncate n :: Int64)
            _ -> assertFailure ("POST /api/run: " ++ show (HC.responseBody resp))
        assertBool "the run completes" =<< eventually 10 ((== Just "completed") <$> runStatus rid)
        detail <- apiGet st ("/api/runs/" ++ show rid)
        recorded <- case at ["requests"] detail of
            Just (Array rs) -> pure (V.length rs)
            other -> assertFailure ("requests: " ++ show other)
        health <- bracket initDb closeDb (`getRunHealth` rid)
        assertEqual "sent" (Right recorded) (healthSent <$> health)
        assertEqual "suspect" (Right False) (healthSuspect <$> health)

--------------------------------------------------------------------------------
-- Not implemented yet: live data
--------------------------------------------------------------------------------

-- | No stub here: @/api/sse@ exists and sends a fixed placeholder object.
testSseCarriesRun :: TestTree
testSseCarriesRun = testCase "/api/sse tells an open dashboard about the live run" $
    withStage $ \st -> withScript (loopScript (sTarget st)) $ \script -> do
        rid <- startFromDashboard st script
        flip finally (stopLeftover st rid) $ do
            req <- HC.parseRequest ("http://127.0.0.1:" ++ show (sPort st) ++ "/api/sse")
            frame <- HC.withResponse req (sManager st) $ \resp ->
                timeout 5000000 (firstFrame (HC.responseBody resp) "")
            let payload = frame >>= BS.stripPrefix "data: " >>= decodeStrict
            assertEqual ("run id in " ++ show frame) (runId rid) (payload >>= at ["run", "id"])

-- | The first event, without the blank line that ends it.
firstFrame :: HC.BodyReader -> BS.ByteString -> IO BS.ByteString
firstFrame br acc
    | not (BS.null rest) = pure frame
    | otherwise = do
        chunk <- HC.brRead br
        if BS.null chunk then pure acc else firstFrame br (acc <> chunk)
  where (frame, rest) = BS.breakSubstring "\n\n" acc

--------------------------------------------------------------------------------
-- Pending
--------------------------------------------------------------------------------

testSecondRunWhileActive :: TestTree
testSecondRunWhileActive = testCaseInfo "PENDING: an MCP run while another run is live" $
    pure "asserts nothing: refuse, queue or allow is open fix 1 in AGENTS.md"
