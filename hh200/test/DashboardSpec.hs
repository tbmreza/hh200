{-# LANGUAGE OverloadedStrings #-}

module DashboardSpec (spec, withTestDb, withScript) where

import           Control.Concurrent (MVar, forkIO, newEmptyMVar, putMVar, takeMVar)
import           Control.Exception (finally)
import           Control.Monad (when)
import           Data.Aeson (Value (..), decodeStrict, encode, object, (.=))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BSC
import qualified Data.ByteString.Lazy as BL
import qualified Data.ByteString.Lazy.Char8 as L8
import qualified Data.CaseInsensitive as CI
import qualified Database.SQLite.Simple as Sqlite
import qualified Network.HTTP.Client as HC
import           Network.HTTP.Types.Status (statusCode)
import           Network.Socket
import qualified Network.Socket.ByteString as NBS
import           Network.Wai.Handler.Warp (testWithApplication)
import           System.Directory (getTemporaryDirectory, listDirectory, removeFile, withCurrentDirectory)
import           System.Environment (setEnv, unsetEnv)
import           System.IO (hClose, openTempFile)
import           System.Timeout (timeout)
import           Test.Tasty
import           Test.Tasty.HUnit
import           Web.Scotty (scottyApp)

import           Hh200.Dashboard (controlSocketPath, dashboardRoutes)
import           Hh200.Database (initDb)

--------------------------------------------------------------------------------
-- Harness
--------------------------------------------------------------------------------

-- | Run the dashboard WAI app on an ephemeral port and hand the caller a
-- manager + port. The server is torn down when the callback returns.
withDashboard :: Bool -> (HC.Manager -> Int -> IO a) -> IO a
withDashboard isDev act = do
    mgr <- HC.newManager HC.defaultManagerSettings
    testWithApplication (scottyApp (dashboardRoutes isDev)) (act mgr)
        `finally` HC.closeManager mgr

getLbs :: HC.Manager -> Int -> String -> IO (HC.Response BL.ByteString)
getLbs mgr port path = do
    req <- HC.parseRequest ("http://127.0.0.1:" ++ show port ++ path)
    HC.httpLbs req mgr

postLbs :: HC.Manager -> Int -> String -> BL.ByteString -> IO (HC.Response BL.ByteString)
postLbs mgr port path body = do
    req <- HC.parseRequest ("http://127.0.0.1:" ++ show port ++ path)
    let req' = req { HC.method = "POST", HC.requestBody = HC.RequestBodyLBS body }
    HC.httpLbs req' mgr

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
-- Database fixtures
--------------------------------------------------------------------------------

-- | Point @HH200_SQLITE@ at a fresh temp file, create the schema the way the
-- binary does ('initDb'), optionally seed a run, run the action, then clean up.
withTestDb :: Bool -> IO a -> IO a
withTestDb seeded act = do
    tmp <- getTemporaryDirectory
    (fp, h) <- openTempFile tmp "hh200-db"
    hClose h
    setEnv "HH200_SQLITE" fp
    conn <- initDb
    when seeded $ do
        Sqlite.execute conn
            "INSERT INTO runs (name, script_path, started_at, ended_at, status, concurrency, rate_limit, control_socket) \
            \VALUES (?, ?, ?, ?, ?, ?, ?, ?)"
            ( "my run" :: String
            , "/tmp/x.hhs" :: String
            , 1234567890 :: Int
            , Nothing :: Maybe Int
            , "running" :: String
            , 5 :: Int
            , 10.5 :: Double
            , "/tmp/cs" :: String
            )
        Sqlite.execute conn
            "INSERT INTO requests (run_id, seq, sent_at, duration_ms, method, url, status_code, error, bytes_in, bytes_out, worker_id) \
            \VALUES (1, 0, 1234567890, 12.5, 'GET', 'http://example.com/x', 200, NULL, 100, 50, 0)"
            ()
        Sqlite.execute conn
            "INSERT INTO request_headers (request_id, direction, name, value) \
            \VALUES (1, 'response', 'Content-Type', 'text/plain')"
            ()
        Sqlite.execute conn
            "INSERT INTO request_bodies (request_id, direction, content, truncated) \
            \VALUES (1, 'response', X'68656C6C6F', 0)"
            ()
    Sqlite.close conn
    act `finally` do
        unsetEnv "HH200_SQLITE"
        removeFile fp

-- | Write a temp @.hhs@ file and point @HH200_SCRIPT_ROOT@ at its directory.
-- The full path is handed to the action; the env var is restored afterwards.
withScript :: String -> (FilePath -> IO a) -> IO a
withScript content act = do
    tmp <- getTemporaryDirectory
    (fp, h) <- openTempFile tmp "hh200-script.hhs"
    hClose h
    writeFile fp content
    setEnv "HH200_SCRIPT_ROOT" tmp
    act fp `finally` do
        unsetEnv "HH200_SCRIPT_ROOT"
        removeFile fp

-- | A @POST \/api\/run{,\/plan}@ request body.
runReq :: FilePath -> Int -> Int -> BL.ByteString
runReq script nvu duration =
    encode $ object
        [ "name" .= ("my run" :: String)
        , "script" .= script
        , "nvu" .= nvu
        , "duration" .= duration
        ]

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
  , testStaticAnyDirectory
  , testStaticDev
  ]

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
testSigForwards = testCase "POST /api/sig forwards the body to the control socket" $ do
    tmp <- getTemporaryDirectory
    (fp, h) <- openTempFile tmp "hh200-uds"
    hClose h
    removeFile fp
    setEnv "HH200_CONTROL_SOCKET" fp
    (withUdsListener fp $ \received ->
        withDashboard False $ \mgr port -> do
            resp <- postLbs mgr port "/api/sig" (BL.fromStrict "pause")
            assertStatus 200 resp
            assertBodyContains "\"ok\"" resp
            msg <- takeMVar received
            assertEqual "forwarded bytes" "pause" msg)
        `finally` unsetEnv "HH200_CONTROL_SOCKET"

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
    unsetEnv "HH200_CONTROL_SOCKET"
    p <- controlSocketPath
    assertEqual "default path" "/tmp/uds_socket" p

testControlSocketEnv :: TestTree
testControlSocketEnv = testCase "HH200_CONTROL_SOCKET overrides the control socket path" $ do
    setEnv "HH200_CONTROL_SOCKET" "/tmp/hh200-spec-socket"
    p <- controlSocketPath `finally` unsetEnv "HH200_CONTROL_SOCKET"
    assertEqual "overridden path" "/tmp/hh200-spec-socket" p

-- | The socket a started run records must be the one @/api/sig@ writes to,
-- otherwise pause/resume/stop from the dashboard reach nobody.
testRunRecordsControlSocket :: TestTree
testRunRecordsControlSocket = testCase "a started run records the dashboard's control socket" $ do
    unsetEnv "HH200_CONTROL_SOCKET"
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

testStaticHashedAsset :: TestTree
testStaticHashedAsset = testCase "prod serves SvelteKit build assets under /_app" $ do
    withDashboard False $ \mgr port -> do
        resp <- getLbs mgr port "/_app/version.json"
        assertStatus 200 resp
        assertBodyContains "\"version\"" resp

-- | The SPA is compiled into the binary, so it is served whatever directory
-- the dashboard starts in, with a content type from each file's extension.
testStaticAnyDirectory :: TestTree
testStaticAnyDirectory = testCase "prod serves the SPA when started outside hh200/" $ do
    entries <- listDirectory "min/_app/immutable/entry"
    script <- case [ e | e <- entries, ".js" `isSuffixOfS` e ] of
        (e:_) -> pure ("/_app/immutable/entry/" ++ e)
        [] -> assertFailure "no entry script in min/_app/immutable/entry" >> pure ""
    tmp <- getTemporaryDirectory
    withCurrentDirectory tmp $ withDashboard False $ \mgr port -> do
        rRoot <- getLbs mgr port "/"
        assertStatus 200 rRoot
        assertBodyContains "<!doctype html>" rRoot
        assertEqual "SPA content type" (Just "text/html; charset=utf-8") (headerValue "Content-Type" rRoot)

        rScript <- getLbs mgr port script
        assertStatus 200 rScript
        assertEqual ("content type of " ++ script) (Just "application/javascript") (headerValue "Content-Type" rScript)

        rEscape <- getLbs mgr port "/_app/../../package.yaml"
        assertBool "no file outside min/ is served"
            (not (BS.isInfixOf "dependencies:" (BL.toStrict (HC.responseBody rEscape))))
  where
    isSuffixOfS suf s = reverse suf == take (length suf) (reverse s)
