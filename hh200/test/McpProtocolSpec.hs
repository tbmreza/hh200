{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | The MCP server at the JSON-RPC level: 'runMcp' on a pair of pipes, fed
-- raw request lines and read back line by line, as an MCP client would.
--
-- The last group drives real runs (a CLI run through 'go', a dashboard run
-- through 'startRun') with the control tools, so pause/resume/stop are
-- checked end to end: MCP -> control socket -> run.
module McpProtocolSpec (spec) where


import           Control.Concurrent (threadDelay)
import           Control.Concurrent.MVar
import           Control.Monad (forM_)
import           Data.Aeson
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString as BS
import           Data.Maybe (isJust)
import           Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Vector as V
import           System.Directory (doesPathExist)
import           System.IO (hClose)
import           System.Timeout (timeout)
import           Test.Tasty
import           Test.Tasty.HUnit

import           Hh200.McpServer (supportedProtocolVersions)
import           Hh200.Runner (RunRequest (..), startRun)
import           Support.Env (withScript, withSocketPath, withTestDb)
import           Support.Mcp (Client (cIn, cDone), at, call, callTool, isToolError, notification, recv, send, sendRaw, toolText, withMcp)
import           Support.Runs (awaitSocket, eventually, knownStatus, loopScript, runStatus, slowLoopScript, startCliRun, withCountingServer)

spec :: TestTree
spec = testGroup "McpProtocol"
  [ testGroup "lifecycle"
      [ testInitializeAgrees
      , testInitializeOffersLatest
      , testNotificationsUnanswered
      , testEofEndsServer
      ]
  , testGroup "errors"
      [ testParseError
      , testInvalidUtf8
      , testNotAnObject
      , testUnknownMethod
      , testUnknownTool
      , testUnknownResource
      ]
  , testGroup "tools"
      [ testToolsList
      , testValidateNonAscii
      , testControlWithoutRun
      ]
  , testGroup "control end to end"
      [ testCliStopTwice
      , testCliPauseResume
      , testDashboardRunStop
      , testLiveSocketNotStolen
      ]
  ]

errorCode :: Value -> Maybe Value
errorCode = at ["error", "code"]

--------------------------------------------------------------------------------
-- Lifecycle
--------------------------------------------------------------------------------

testInitializeAgrees :: TestTree
testInitializeAgrees = testCase "initialize agrees to a supported protocol version" $
    withMcp $ \c -> forM_ supportedProtocolVersions $ \v -> do
        r <- call c 1 "initialize" (object ["protocolVersion" .= v, "capabilities" .= object []])
        assertEqual "id echoed" (Just (Number 1)) (at ["id"] r)
        assertEqual "version" (Just (String v)) (at ["result", "protocolVersion"] r)
        assertEqual "server name" (Just (String "hh200-mcp")) (at ["result", "serverInfo", "name"] r)
        assertBool "advertises tools" (at ["result", "capabilities", "tools"] r /= Nothing)
        assertBool "advertises resources" (at ["result", "capabilities", "resources"] r /= Nothing)

testInitializeOffersLatest :: TestTree
testInitializeOffersLatest = testCase "initialize offers the newest version for an unknown one" $
    withMcp $ \c -> do
        r <- call c 1 "initialize" (object ["protocolVersion" .= ("1999-01-01" :: Text)])
        assertEqual "version" (String <$> take 1 supportedProtocolVersions) (maybe [] pure (at ["result", "protocolVersion"] r))

testNotificationsUnanswered :: TestTree
testNotificationsUnanswered = testCase "notifications get no response, known or not" $
    withMcp $ \c -> do
        send c (notification "notifications/initialized")
        send c (notification "notifications/cancelled")
        send c (notification "no/such/method")
        sendRaw c ""  -- a blank line is skipped too
        r <- call c 7 "ping" (object [])
        assertEqual "the next response answers the ping" (Just (Number 7)) (at ["id"] r)
        assertEqual "ping result" (Just (object [])) (at ["result"] r)

testEofEndsServer :: TestTree
testEofEndsServer = testCase "end of input ends the server" $
    withMcp $ \c -> do
        _ <- call c 1 "ping" (object [])
        hClose (cIn c)
        r <- timeout 5000000 (readMVar (cDone c))
        assertEqual "runMcp returned" (Just ()) r

--------------------------------------------------------------------------------
-- Errors
--------------------------------------------------------------------------------

testParseError :: TestTree
testParseError = testCase "malformed JSON is -32700 with a null id, and the server carries on" $
    withMcp $ \c -> do
        sendRaw c "{not json"
        r <- recv c
        assertEqual "code" (Just (Number (-32700))) (errorCode r)
        assertEqual "id" (Just Null) (at ["id"] r)
        r2 <- call c 2 "ping" (object [])
        assertEqual "still answering" (Just (Number 2)) (at ["id"] r2)

testInvalidUtf8 :: TestTree
testInvalidUtf8 = testCase "invalid UTF-8 is a parse error, not the end of the session" $
    withMcp $ \c -> do
        sendRaw c ("{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"ping\",\"x\":\"" <> BS.pack [0xff, 0xfe] <> "\"}")
        r <- recv c
        assertEqual "code" (Just (Number (-32700))) (errorCode r)
        r2 <- call c 2 "ping" (object [])
        assertEqual "still answering" (Just (Number 2)) (at ["id"] r2)

testNotAnObject :: TestTree
testNotAnObject = testCase "a JSON value that isn't a request object is -32600" $
    withMcp $ \c -> do
        sendRaw c "[1,2,3]"
        r <- recv c
        assertEqual "code" (Just (Number (-32600))) (errorCode r)

testUnknownMethod :: TestTree
testUnknownMethod = testCase "an unknown method is -32601" $
    withMcp $ \c -> do
        r <- call c 3 "prompts/list" (object [])
        assertEqual "code" (Just (Number (-32601))) (errorCode r)
        assertEqual "id" (Just (Number 3)) (at ["id"] r)

testUnknownTool :: TestTree
testUnknownTool = testCase "an unknown tool is -32602" $
    withMcp $ \c -> do
        r <- callTool c 4 "launch_rockets" (object [])
        assertEqual "code" (Just (Number (-32602))) (errorCode r)

testUnknownResource :: TestTree
testUnknownResource = testCase "an unknown resource is -32002 with the uri as data" $
    withMcp $ \c -> do
        r <- call c 5 "resources/read" (object ["uri" .= ("hh200://nope" :: Text)])
        assertEqual "code" (Just (Number (-32002))) (errorCode r)
        assertEqual "data.uri" (Just (String "hh200://nope")) (at ["error", "data", "uri"] r)

--------------------------------------------------------------------------------
-- Tools
--------------------------------------------------------------------------------

testToolsList :: TestTree
testToolsList = testCase "tools/list names the four tools" $
    withMcp $ \c -> do
        r <- call c 1 "tools/list" (object [])
        let names = case at ["result", "tools"] r of
                Just (Array xs) -> [ n | Object o <- V.toList xs, Just (String n) <- [KM.lookup "name" o] ]
                _ -> []
        assertEqual "names" ["pause", "resume", "stop", "validate_script"] names

-- | The request arrives as UTF-8 bytes whatever the locale; the diagnostic
-- quotes the offending token, so a mangled decode would show here.
testValidateNonAscii :: TestTree
testValidateNonAscii = testCase "validate_script sees non-ASCII text intact" $
    withMcp $ \c -> do
        ok <- callTool c 1 "validate_script"
            (object ["script" .= ("POST http://localhost:9999/echo\n{ \"s\": \"日本語 é ✓\" }\nHTTP 200\n" :: Text)])
        assertBool "not a tool error" (not (isToolError ok))
        assertEqual "valid" (Just (Bool True)) (decodeText (toolText ok) >>= at ["ok"])
  where
    decodeText = decodeStrict . TE.encodeUtf8

testControlWithoutRun :: TestTree
testControlWithoutRun = testCase "a control tool with no run says so" $
    withSocketPath $ \_ -> withMcp $ \c -> do
        r <- callTool c 1 "pause" (object [])
        assertBool "tool error" (isToolError r)
        assertBool ("explains: " ++ T.unpack (toolText r)) ("no hh200 run is listening" `T.isInfixOf` toolText r)

--------------------------------------------------------------------------------
-- Control, end to end
--------------------------------------------------------------------------------

-- | Two runs in a row on one socket path: the second must still be
-- controllable, and each run removes its socket file when it ends.
testCliStopTwice :: TestTree
testCliStopTwice = testCase "stop ends a CLI run, twice in a row on the same socket" $
    withSocketPath $ \sock -> withTestDb False $ withCountingServer $ \hits port ->
        withScript (loopScript port) $ \script -> withMcp $ \c ->
            forM_ [1, 2 :: Int] $ \n -> do
                finished <- startCliRun script
                awaitSocket sock
                sending <- eventually 5 ((> 0) <$> hits)
                assertBool "the run is sending requests" sending
                r <- callTool c n "stop" (object [])
                assertBool ("stop accepted (run " ++ show n ++ "): " ++ T.unpack (toolText r)) (not (isToolError r))
                ended <- timeout 5000000 (takeMVar finished)
                case ended of
                    Nothing -> assertFailure ("run " ++ show n ++ " ignored stop")
                    Just (Left e) -> assertFailure ("run " ++ show n ++ " failed: " ++ show e)
                    Just (Right ()) -> pure ()
                gone <- eventually 2 (not <$> doesPathExist sock)
                assertBool "the run removes its socket file" gone

testCliPauseResume :: TestTree
testCliPauseResume = testCase "pause holds a CLI run and resume restarts it" $
    withSocketPath $ \sock -> withTestDb False $ withCountingServer $ \hits port ->
        withScript (loopScript port) $ \script -> withMcp $ \c -> do
            finished <- startCliRun script
            awaitSocket sock
            _ <- eventually 5 ((> 0) <$> hits)
            r <- callTool c 1 "pause" (object [])
            assertBool "pause accepted" (not (isToolError r))
            threadDelay 300000  -- let in-flight requests land
            before <- hits
            threadDelay 500000
            during <- hits
            assertEqual "no requests while paused" before during
            _ <- callTool c 2 "resume" (object [])
            moving <- eventually 5 ((> during) <$> hits)
            assertBool "requests again after resume" moving
            _ <- callTool c 3 "stop" (object [])
            ended <- timeout 5000000 (takeMVar finished)
            assertBool "run ended after stop" (isJust ended)

-- | Dashboard runs listen on the control socket too.
testDashboardRunStop :: TestTree
testDashboardRunStop = testCase "stop ends a dashboard run" $
    withSocketPath $ \sock -> withTestDb False $ withCountingServer $ \hits port ->
        withScript (loopScript port) $ \script -> withMcp $ \c -> do
            started <- startRun (RunRequest "mcp stop" (T.pack script) 1 30 0)
            rid <- either (\e -> assertFailure ("startRun: " ++ show e) >> pure 0) pure started
            awaitSocket sock
            _ <- eventually 5 ((> 0) <$> hits)
            r <- callTool c 1 "stop" (object [])
            assertBool ("stop accepted: " ++ T.unpack (toolText r)) (not (isToolError r))
            done <- eventually 5 ((== Just "completed") <$> runStatus rid)
            assertBool "run marked completed well before its 30 s" done
            gone <- eventually 2 (not <$> doesPathExist sock)
            assertBool "the run removes its socket file" gone

-- | A second run must not unlink the socket of a run that is still alive.
testLiveSocketNotStolen :: TestTree
testLiveSocketNotStolen = testCase "a second run leaves a live run's socket alone" $
    withSocketPath $ \sock -> withTestDb False $ withCountingServer $ \hits port ->
        withScript (loopScript port) $ \script -> withMcp $ \c -> do
            first <- startCliRun script
            awaitSocket sock
            _ <- eventually 5 ((> 0) <$> hits)
            -- The second run warns and carries on without a listener, and ends
            -- on its own timer. Its 12 s must outlast everything before the
            -- status check: 0.2 s + up to 5 s for the first run to stop + up
            -- to 2 s to read the status (about 7 s), or "running" could be
            -- "completed" for reasons that have nothing to do with stop. It
            -- requests slowly so that it has few captures to flush once its
            -- timer fires, and completes soon after.
            started <- withScript (slowLoopScript port) $ \slow ->
                startRun (RunRequest "second" (T.pack slow) 1 12 0)
            rid <- either (\e -> assertFailure ("startRun: " ++ show e) >> pure 0) pure started
            threadDelay 200000
            _ <- callTool c 1 "stop" (object [])
            ended <- timeout 5000000 (takeMVar first)
            assertBool "the first run still got stop" (isJust ended)
            status <- knownStatus 2 rid
            assertEqual "the second run is unaffected" (Just "running") status
            settled <- eventually 20 ((== Just "completed") <$> runStatus rid)
            assertBool "the second run ends on its own timer" settled
