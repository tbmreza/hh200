{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | What the dashboard's pages and API answer: runs and requests read from the
-- database, scripts started and refused, control words forwarded, and the
-- built front end served from the binary. Only this machine can ask, and no
-- other website through its browser.
module DashboardSpec (spec) where

import           Control.Concurrent (MVar, forkIO, killThread, newEmptyMVar, putMVar, takeMVar, threadDelay)
import           Control.Exception (IOException, bracket, finally, try)
import           Data.Aeson (Value (..), decodeStrict)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BSC
import qualified Data.ByteString.Lazy as BL
import qualified Data.ByteString.Lazy.Char8 as L8
import qualified Data.CaseInsensitive as CI
import qualified Network.HTTP.Client as HC
import           Network.HTTP.Types.Status (statusCode)
import           Network.Socket
import qualified Network.Socket.ByteString as NBS
import           Data.List (isSuffixOf)
import           System.Directory (listDirectory, withCurrentDirectory)
import           System.Timeout (timeout)
import           Test.Tasty
import           Test.Tasty.HUnit

import           Hh200.Dashboard (controlSocketPath, startServer)
import           Support.Dashboard (getLbs, postLbs, runReq, withDashboard)
import           Support.Env (withEnvVar, withScript, withSocketPath, withTempDir, withTestDb, withoutEnvVar)
import           Support.Script (refusedPort)

--------------------------------------------------------------------------------
-- Harness
--------------------------------------------------------------------------------

assertStatus :: Int -> HC.Response a -> IO ()
assertStatus expected resp =
    assertEqual ("expected status " ++ show expected) expected (statusCode (HC.responseStatus resp))

assertBodyContains :: String -> HC.Response BL.ByteString -> IO ()
assertBodyContains needle resp =
    assertBool ("body should contain " ++ show needle)
        (BS.isInfixOf (BSC.pack needle) (BL.toStrict (HC.responseBody resp)))

headerValue :: String -> HC.Response a -> Maybe BS.ByteString
headerValue name resp = lookup (CI.mk (BSC.pack name)) (HC.responseHeaders resp)

--------------------------------------------------------------------------------
-- Tests
--------------------------------------------------------------------------------

spec :: TestTree
spec = testGroup "Dashboard"
  [ testRunsEmpty
  , testRunsSeeded
  , testLiveRunSeeded
  , testLiveRunEmpty
  , testRunDetailSeeded
  , testRunDetailNotFound
  , testRunPlanValid
  , testRunPlanInvalid
  , testRunStartInserts
  , testRunStartRejected
  , testSigForwards
  , testControlSocketDefault
  , testControlSocketEnv
  , testRunRecordsControlSocket
  , testSse
  , testSseFramesAreJson
  , testStaticProd
  , testStaticHashedAsset
  , testStaticDev
  , testStaticOutsideProject
  , testLocalOnly
  , testOtherSites
  ]

-- What a browser sends for a page of another site, one whose name points at
-- 127.0.0.1, and the dashboard's own page (behind Vite's proxy too).
testOtherSites :: TestTree
testOtherSites = testCase "a request from another website is refused, and starts nothing" $
    withTestDb False $ withScript "GET http://localhost:1/x\nHTTP 200\n" $ \fp ->
        withDashboard False $ \mgr port -> do
            let own = "localhost:" <> BSC.pack (show port)
                post path headers = do
                    req <- HC.parseRequest ("http://127.0.0.1:" ++ show port ++ path)
                    statusCode . HC.responseStatus <$> HC.httpLbs req
                        { HC.method = "POST", HC.requestHeaders = headers
                        , HC.requestBody = HC.RequestBodyLBS (runReq fp 1 0) } mgr
            refused <- mapM (post "/api/run")
                [ [("Host", own), ("Origin", "https://evil.example")]
                , [("Host", own), ("Origin", "null")]
                , [("Host", own), ("Origin", "http://localhost:3000")]
                , [("Host", "evil.example:8089"), ("Origin", "http://evil.example:8089")]
                , [("Host", "localhost.evil.example")]
                ]
            refused @?= replicate 5 403
            runs <- getLbs mgr port "/api/runs"
            assertBodyContains "\"runs\":[]" runs
            -- Only planned: a run would still be printing during the next test.
            accepted <- mapM (post "/api/run/plan")
                [ [("Host", own), ("Origin", "http://" <> own)]
                , [("Host", "localhost:5173"), ("Origin", "http://localhost:5173")]
                , []
                ]
            accepted @?= replicate 3 200

-- The server has no login, so it must not answer on the machine's other
-- addresses. 127.0.0.2 stands for them: Linux accepts connections to it only
-- for a server that listens on every address.
testLocalOnly :: TestTree
testLocalOnly = testCase "the dashboard listens on 127.0.0.1 only" $ do
    port <- refusedPort
    bracket (forkIO (startServer port)) killThread $ \_ -> do
        up <- timeout 5000000 (untilConnects port)
        assertEqual "answers on 127.0.0.1" (Just ()) up
        other <- connects (127, 0, 0, 2) port
        assertBool "must not answer on 127.0.0.2" (not other)
  where
    untilConnects port = do
        ok <- connects (127, 0, 0, 1) port
        if ok then pure () else threadDelay 20000 >> untilConnects port

    connects addr port = do
        r <- try $ timeout 1000000 $
            bracket (socket AF_INET Stream defaultProtocol) close $ \s ->
                connect s (SockAddrInet (fromIntegral port) (tupleToHostAddress addr))
        pure $ case r of
            Left (_ :: IOException) -> False
            Right done              -> done == Just ()

testRunsEmpty :: TestTree
testRunsEmpty = testCase "GET /api/runs returns an empty list" $ do
    withTestDb False $ do
        withDashboard False $ \mgr port -> do
            resp <- getLbs mgr port "/api/runs"
            assertStatus 200 resp
            assertBodyContains "\"runs\":[]" resp

testRunsSeeded :: TestTree
testRunsSeeded = testCase "GET /api/runs returns seeded rows" $ do
    withTestDb True $ do
        withDashboard False $ \mgr port -> do
            resp <- getLbs mgr port "/api/runs"
            assertStatus 200 resp
            assertBodyContains "\"name\":\"my run\"" resp
            assertBodyContains "\"started_at\":1234567890" resp
            assertBodyContains "\"ended_at\":null" resp
            assertBodyContains "\"status\":\"running\"" resp
            assertBodyContains "\"concurrency\":5" resp
            assertBodyContains "\"rate_limit\":10.5" resp

testLiveRunSeeded :: TestTree
testLiveRunSeeded = testCase "GET /api/runs/live returns the running run" $ do
    withTestDb True $ do
        withDashboard False $ \mgr port -> do
            resp <- getLbs mgr port "/api/runs/live"
            assertStatus 200 resp
            assertBodyContains "\"name\":\"my run\"" resp
            assertBodyContains "\"state\":\"running\"" resp

testLiveRunEmpty :: TestTree
testLiveRunEmpty = testCase "GET /api/runs/live returns null run when none running" $ do
    withTestDb False $ do
        withDashboard False $ \mgr port -> do
            resp <- getLbs mgr port "/api/runs/live"
            assertStatus 200 resp
            assertBodyContains "\"run\":null" resp
            assertBodyContains "\"state\":\"running\"" resp

testRunDetailSeeded :: TestTree
testRunDetailSeeded = testCase "GET /api/runs/:id returns the run with its requests" $ do
    withTestDb True $ do
        withDashboard False $ \mgr port -> do
            resp <- getLbs mgr port "/api/runs/1"
            assertStatus 200 resp
            assertBodyContains "\"name\":\"my run\"" resp
            assertBodyContains "\"seq\":0" resp
            assertBodyContains "\"method\":\"GET\"" resp
            assertBodyContains "\"url\":\"http://example.com/x\"" resp
            assertBodyContains "\"status_code\":200" resp
            assertBodyContains "\"name\":\"Content-Type\"" resp
            assertBodyContains "\"content\":\"aGVsbG8=\"" resp

testRunDetailNotFound :: TestTree
testRunDetailNotFound = testCase "GET /api/runs/:id returns 404 for unknown id" $ do
    withTestDb True $ do
        withDashboard False $ \mgr port -> do
            resp <- getLbs mgr port "/api/runs/999"
            assertStatus 404 resp

testRunPlanValid :: TestTree
testRunPlanValid = testCase "POST /api/run/plan returns foresee for a valid script" $ do
    withScript "GET http://localhost:1/x\nHTTP 200\n" $ \fp ->
        withTestDb False $ do
            withDashboard False $ \mgr port -> do
                resp <- postLbs mgr port "/api/run/plan" (runReq fp 5 0)
                assertStatus 200 resp
                assertBodyContains "\"scriptValid\":true" resp
                assertBodyContains "\"inFlightCeiling\":5" resp
                assertBodyContains "\"wallClock\":\"single-shot\"" resp
                assertBodyContains "\"callItems\":1" resp
                assertBodyContains "\"rateLimitSource\":\"none\"" resp

testRunPlanInvalid :: TestTree
testRunPlanInvalid = testCase "POST /api/run/plan reports a parse error" $ do
    withScript "not a script\n" $ \fp ->
        withTestDb False $ do
            withDashboard False $ \mgr port -> do
                resp <- postLbs mgr port "/api/run/plan" (runReq fp 1 0)
                assertStatus 200 resp
                assertBodyContains "\"scriptValid\":false" resp
                assertBodyContains "\"errors\"" resp

testRunStartInserts :: TestTree
testRunStartInserts = testCase "POST /api/run starts a run that shows in the list" $ do
    withScript "GET http://localhost:1/x\nHTTP 200\n" $ \fp ->
        withTestDb False $ do
            withDashboard False $ \mgr port -> do
                resp <- postLbs mgr port "/api/run" (runReq fp 1 0)
                assertStatus 200 resp
                assertBodyContains "\"id\"" resp
                list <- getLbs mgr port "/api/runs"
                assertBodyContains "\"name\":\"my run\"" list

testRunStartRejected :: TestTree
testRunStartRejected = testCase "POST /api/run rejects an escaping script path" $ do
    withScript "GET http://localhost:1/x\nHTTP 200\n" $ \fp ->
        withTestDb False $ do
            withDashboard False $ \mgr port -> do
                resp <- postLbs mgr port "/api/run" (runReq "/etc/passwd" 1 0)
                assertStatus 422 resp

testSigForwards :: TestTree
testSigForwards = testCase "POST /api/sig forwards the body to the control socket" $
    withSocketPath $ \fp -> withUdsListener fp $ \received ->
        withDashboard False $ \mgr port -> do
            resp <- postLbs mgr port "/api/sig" (BL.fromStrict "pause")
            assertStatus 200 resp
            assertBodyContains "\"ok\"" resp
            msg <- takeMVar received
            assertEqual "forwarded bytes" "pause" msg

-- | Bind a Unix socket, accept one connection, read until EOF, and store the
-- received bytes in the returned MVar.
withUdsListener :: FilePath -> (MVar BS.ByteString -> IO a) -> IO a
withUdsListener path act = do
    mvar <- newEmptyMVar
    s <- socket AF_UNIX Stream defaultProtocol
    bind s (SockAddrUnix path)
    listen s 1
    _ <- forkIO $ do
        (conn, _) <- accept s
        bs <- recvAll conn
        putMVar mvar bs
        close conn
        close s
    act mvar `finally` close s
  where
    recvAll conn = go BS.empty
      where
        go acc = do
            chunk <- NBS.recv conn 4096
            if BS.null chunk then pure acc else go (acc <> chunk)

testSse :: TestTree
testSse = testCase "GET /api/sse streams event-source frames" $ do
    withDashboard False $ \mgr port -> do
        req <- HC.parseRequest ("http://127.0.0.1:" ++ show port ++ "/api/sse")
        HC.withResponse req mgr $ \resp -> do
            assertStatus 200 resp
            assertEqual "event-stream content-type"
                (Just "text/event-stream") (headerValue "Content-Type" resp)
            assertEqual "no-cache cache-control"
                (Just "no-cache") (headerValue "Cache-Control" resp)
            chunk <- readUntilFrame (HC.responseBody resp)
            assertBool "frame begins with data:" ("data: " `BS.isPrefixOf` chunk)
            assertBool "frame carries a JSON payload" ("nested" `BS.isInfixOf` chunk)

-- | Read from the SSE body reader until a full @\\n\\n@-terminated frame is
-- collected (or the stream ends / a cap is hit). The endpoint never closes, so
-- we must not block forever.
readUntilFrame :: HC.BodyReader -> IO BS.ByteString
readUntilFrame br = go BS.empty (10 :: Int)
  where
    go acc 0 = pure acc
    go acc n = do
        chunk <- HC.brRead br
        if BS.null chunk
            then pure acc
            else if "\n\n" `BS.isInfixOf` (acc <> chunk)
                then pure (acc <> chunk)
                else go (acc <> chunk) (n - 1)

testStaticProd :: TestTree
testStaticProd = testCase "prod serves the SvelteKit SPA and static assets" $ do
    withDashboard False $ \mgr port -> do
        rRoot <- getLbs mgr port "/"
        assertStatus 200 rRoot
        assertBodyContains "<!doctype html>" rRoot
        assertBodyContains "<html" rRoot

        rRoute <- getLbs mgr port "/some/client/route"
        assertStatus 200 rRoute
        assertBodyContains "<!doctype html>" rRoute

        rRobots <- getLbs mgr port "/robots.txt"
        assertStatus 200 rRobots
        assertBodyContains "User-agent" rRobots

testStaticDev :: TestTree
testStaticDev = testCase "dev does not serve the SPA file" $ do
    withDashboard True $ \mgr port -> do
        resp <- getLbs mgr port "/"
        assertStatus 200 resp
        assertEqual "empty body in dev" "" (L8.unpack (HC.responseBody resp))

--------------------------------------------------------------------------------
-- Regression guards
--------------------------------------------------------------------------------

testControlSocketDefault :: TestTree
testControlSocketDefault = testCase "control socket defaults to /tmp/uds_socket" $ do
    p <- withoutEnvVar "HH200_CONTROL_SOCKET" controlSocketPath
    assertEqual "default path" "/tmp/uds_socket" p

testControlSocketEnv :: TestTree
testControlSocketEnv = testCase "HH200_CONTROL_SOCKET overrides the control socket path" $ do
    p <- withEnvVar "HH200_CONTROL_SOCKET" "/tmp/hh200-spec-socket" controlSocketPath
    assertEqual "overridden path" "/tmp/hh200-spec-socket" p

-- | The socket a started run records must be the one @/api/sig@ writes to,
-- otherwise pause/resume/stop from the dashboard reach nobody.
testRunRecordsControlSocket :: TestTree
testRunRecordsControlSocket = testCase "a started run records the dashboard's control socket" $ withoutEnvVar "HH200_CONTROL_SOCKET" $ do
    expected <- controlSocketPath
    withScript "GET http://localhost:1/x\nHTTP 200\n" $ \fp ->
        withTestDb False $ do
            withDashboard False $ \mgr port -> do
                resp <- postLbs mgr port "/api/run" (runReq fp 1 0)
                assertStatus 200 resp
                list <- getLbs mgr port "/api/runs"
                assertBodyContains ("\"control_socket\":" ++ show expected) list

-- | Every frame on @/api/sse@ is a @data: <json>@ line; check two in a row.
testSseFramesAreJson :: TestTree
testSseFramesAreJson = testCase "GET /api/sse frames carry well-formed JSON objects" $ do
    withDashboard False $ \mgr port -> do
        req <- HC.parseRequest ("http://127.0.0.1:" ++ show port ++ "/api/sse")
        HC.withResponse req mgr $ \resp -> do
            mFrames <- timeout 15000000 (collectFrames (HC.responseBody resp) 2)
            case mFrames of
                Nothing -> assertFailure "timed out waiting for two SSE frames"
                Just frames -> mapM_ checkFrame frames
  where
    checkFrame f =
        case BS.stripPrefix "data: " f of
            Nothing -> assertFailure ("frame lacks data: prefix: " ++ show f)
            Just payload -> case decodeStrict payload :: Maybe Value of
                Just (Object _) -> pure ()
                other -> assertFailure ("payload is not a JSON object: " ++ show payload ++ " -> " ++ show other)

-- | Collect @n@ complete @\\n\\n@-terminated frames (terminator stripped).
collectFrames :: HC.BodyReader -> Int -> IO [BS.ByteString]
collectFrames br n = go BS.empty []
  where
    go buf acc
        | length acc >= n = pure (take n (reverse acc))
        | otherwise =
            let (frame, rest) = BS.breakSubstring "\n\n" buf
            in if not (BS.null rest)
                then go (BS.drop 2 rest) (frame : acc)
                else do
                    chunk <- HC.brRead br
                    if BS.null chunk
                        then pure (reverse acc)
                        else go (buf <> chunk) acc

-- | The SPA is embedded in the binary, so the dashboard serves it whatever the
-- working directory, with a content type browsers accept for module scripts.
testStaticOutsideProject :: TestTree
testStaticOutsideProject = testCase "prod serves the embedded SPA outside hh200/" $ do
    js <- filter (".js" `isSuffixOf`) <$> listDirectory "min/_app/immutable/entry"
    jsName <- case js of
        (f:_) -> pure f
        []    -> assertFailure "no JS entry in min/_app/immutable/entry" >> pure ""
    withTempDir $ \tmp -> withCurrentDirectory tmp $ withDashboard False $ \mgr port -> do
        rRoot <- getLbs mgr port "/some/client/route"
        assertStatus 200 rRoot
        assertBodyContains "<!doctype html>" rRoot
        rVersion <- getLbs mgr port "/_app/version.json"
        assertStatus 200 rVersion
        assertBodyContains "\"version\"" rVersion
        rJs <- getLbs mgr port ("/_app/immutable/entry/" ++ jsName)
        assertStatus 200 rJs
        let ct = lookup (CI.mk "Content-Type") (HC.responseHeaders rJs)
        assertBool ("JS content type, got " ++ show ct)
            (ct `elem` [Just "text/javascript", Just "application/javascript"])

testStaticHashedAsset :: TestTree
testStaticHashedAsset = testCase "prod serves SvelteKit build assets under /_app" $ do
    withDashboard False $ \mgr port -> do
        resp <- getLbs mgr port "/_app/version.json"
        assertStatus 200 resp
        assertBodyContains "\"version\"" resp
