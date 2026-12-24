{-# LANGUAGE OverloadedStrings #-}

-- | 'fetchBody', what @hh200 -o PATH@ runs: the last response body, byte for
-- byte, only when every request passed its checks; nothing when a check
-- fails or the body arrives cut short (so @hh200 -o - … | sh@ never runs a
-- partial script); and no run recorded.
module FetchBodySpec (spec) where

import qualified Data.Text as Text
import           Control.Concurrent (forkIO, killThread, threadDelay)
import           Control.Monad.IO.Class (liftIO)
import qualified Network.HTTP.Client as HC
import           Control.Exception (bracket)
import           Control.Monad (forM_, forever, void)
import qualified Data.ByteString as BS
import           Data.ByteString.Builder (byteString, intDec)
import qualified Data.ByteString.Lazy as BL
import qualified Data.CaseInsensitive as CI
import           Data.List (sort)
import           Network.HTTP.Types.Status (status404)
import qualified Network.Wai as Wai
import           Network.Wai.Handler.Warp (testWithApplication)
import qualified Network.Socket as N
import qualified Network.Socket.ByteString as NBS
import           Test.Tasty
import           Test.Tasty.HUnit
import qualified Web.Scotty as S

import           DashboardSpec (withTestDb)
import           ForegroundRunSpec (withStderrCaptured)
import           Hh200.Database (RequestDetail (..), RequestRow (..), RunRow (..), closeDb, initDb, listRequestsByRun, listRuns)
import           Hh200.Inputs (RunInputs (..), defaultRunInputs)
import           Hh200.Runner (fetchBody, runOnce)
import           Hh200.Scanner (analyze, replaceStr)
import           Hh200.Execution (buildRequest)
import           Hh200.Types (Script (..), newEnv, snippet)

spec :: TestTree
spec = testGroup "fetchBody (hh200 -o)"
    [ testCase "a passing request gives its body" $
        withServer $ \port -> do
            got <- fetch port "GET http://127.0.0.1:PORT/script\n"
            assertEqual "body" (Just scriptBody) got

    , testCase "the body is bytes, not text: every byte value comes back unchanged" $
        withServer $ \port -> do
            got <- fetch port "GET http://127.0.0.1:PORT/bin\n"
            assertEqual "body" (Just binBody) got

    , testCase "a redirect is followed" $
        withServer $ \port -> do
            got <- fetch port "GET http://127.0.0.1:PORT/redir\n"
            assertEqual "body" (Just scriptBody) got

    , testCase "an unexpected status gives nothing, though the response had a body" $
        withServer $ \port -> do
            got <- fetch port "GET http://127.0.0.1:PORT/missing\n"
            assertEqual "body" Nothing got

    , testCase "an expected non-200 status passes" $
        withServer $ \port -> do
            got <- fetch port "GET http://127.0.0.1:PORT/missing\nHTTP 404\n"
            assertEqual "body" (Just "echo not-found\n") got

    , testCase "with several requests, the last one's body" $
        withServer $ \port -> do
            got <- fetch port "GET http://127.0.0.1:PORT/bin\n\nGET http://127.0.0.1:PORT/script\n"
            assertEqual "body" (Just scriptBody) got

    , testCase "a failed earlier request gives nothing" $
        withServer $ \port -> do
            got <- fetch port "GET http://127.0.0.1:PORT/missing\n\nGET http://127.0.0.1:PORT/script\n"
            assertEqual "body" Nothing got

    , testCase "a body shorter than its Content-Length gives nothing" $
        withRawServer shortBody $ \port -> do
            got <- fetch port "GET http://127.0.0.1:PORT/\n"
            assertEqual "body" Nothing got

    , testCase "a chunked body cut off mid-stream gives nothing" $
        withRawServer cutChunked $ \port -> do
            got <- fetch port "GET http://127.0.0.1:PORT/\n"
            assertEqual "body" Nothing got

    , testCase "nothing is recorded: no runs row" $
        withServer $ \port -> do
            _ <- fetch port "GET http://127.0.0.1:PORT/script\n"
            conn <- initDb
            runs <- listRuns conn
            closeDb conn
            assertEqual "runs" 0 (length runs)

    , testCase "recording is by request: a completed run with its request" $
        withServer $ \port -> do
            script <- compiled port "GET http://127.0.0.1:PORT/script?q=1\n"
            got <- runOnce (Just ("one-off", "")) defaultRunInputs script
            assertEqual "body" (Just scriptBody) got
            conn <- initDb
            runs <- listRuns conn
            assertEqual "runs" [("one-off", "completed")] [ (runName r, runStatus r) | r <- runs ]
            reqs <- mapM (listRequestsByRun conn . runId) runs
            closeDb conn
            assertEqual "url, with one ?" (Right [Text.pack ("http://127.0.0.1:" ++ show port ++ "/script?q=1")])
                (map (requestUrl . detailRow) . concat <$> sequence reqs)

    , testCase "a recorded one-off that fails is a failed run" $
        withServer $ \port -> do
            script <- compiled port "GET http://127.0.0.1:PORT/missing\n"
            got <- runOnce (Just ("one-off", "")) defaultRunInputs script
            assertEqual "body" Nothing got
            conn <- initDb
            runs <- listRuns conn
            closeDb conn
            assertEqual "status" ["failed"] (map runStatus runs)

    , testCase "only the script's headers are sent" $
        withServer $ \port -> do
            got <- fetch port "GET http://127.0.0.1:PORT/headers\nX-Mine: 1\n"
            assertEqual "header names" (Just "accept-encoding,host,x-mine") got

    , testCase "a script that expects a redirect gets the redirect itself" $
        withServer $ \port -> do
            shown <- fetch port "GET http://127.0.0.1:PORT/redir\nHTTP 301 302\nLocation: /script\n"
            assertEqual "body" (Just "") shown
            followed <- fetch port "GET http://127.0.0.1:PORT/redir\nHTTP 200\n"
            assertEqual "body" (Just scriptBody) followed

    , testCase "--verbose shows both heads on stderr, without the script's credentials" $
        withServer $ \port -> do
            (got, _, _, err) <- withStderrCaptured $ do
                script <- compiled port "GET http://127.0.0.1:PORT/redir\nAuthorization: Bearer s3cret\nHTTP 302\n"
                body <- fetchBody defaultRunInputs { riVerbose = True } script
                pure (body, (), ())
            assertEqual "body" (Just "") got
            let shown = lines err
            forM_ ["> GET http://127.0.0.1:" ++ show port ++ "/redir", "> Authorization: [REDACTED]", "< 302 Found", "< Location: /script"] $ \l ->
                assertBool (l ++ " in " ++ show shown) (l `elem` shown)

    , testCase "[Configs] timeout ends a slow request, start or body, and says so" $ do
        failsSaying "GET http://127.0.0.1:PORT/slow\n[Configs]\ntimeout: 200ms\n"
            [ "error: GET http://127.0.0.1:PORT/slow: the response wasn't complete within 200ms ([Configs] timeout)" ]
        failsSaying "GET http://127.0.0.1:PORT/drip\n[Configs]\ntimeout: 200ms\n"
            [ "error: GET http://127.0.0.1:PORT/drip: the response wasn't complete within 200ms ([Configs] timeout)" ]

    , testCase "[Configs] timeout leaves a response in time alone, and lifts the 30 s limit" $
        withServer $ \port -> do
            got <- fetch port "GET http://127.0.0.1:PORT/script\n[Configs]\ntimeout: 60s\n"
            assertEqual "body" (Just scriptBody) got
            script <- compiled port "GET http://127.0.0.1:PORT/script\n[Configs]\ntimeout: 60s\n"
            reqs <- mapM (buildRequest Nothing newEnv) (callItems script)
            assertEqual "response timeout" [HC.responseTimeoutNone] (map HC.responseTimeout reqs)

    , testCase "[Configs] events reads that many of an endless stream, and runs the checks" $
        withServer $ \port -> do
            got <- fetch port "GET http://127.0.0.1:PORT/events\n[Configs]\nevents: 2\nHTTP 200\nContent-Type: text/event-stream\n"
            assertEqual "body" (Just ": hi\n\ndata: accept=none\n\ndata: 2\n\n") got

    , testCase "[Configs] events: a failed check on an endless stream is reported" $
        failsSaying "GET http://127.0.0.1:PORT/events\n[Configs]\nevents: 1\nHTTP 200\nX-No: 1\n"
            [ "error: GET http://127.0.0.1:PORT/events: response header X-No is missing, expected \"1\""
            , "  : hi", "  ", "  data: accept=none" ]

    , testCase "[Configs] events: too few in time, or before the end, fails and shows them" $ do
        failsSaying "GET http://127.0.0.1:PORT/quiet\n[Configs]\nevents: 3\ntimeout: 300ms\n"
            [ "error: GET http://127.0.0.1:PORT/quiet: got 1 event within 300ms, expected 3 ([Configs] timeout)"
            , "  data: only" ]
        failsSaying "GET http://127.0.0.1:PORT/script\n[Configs]\nevents: 3\n"
            [ "error: GET http://127.0.0.1:PORT/script: the response ended after 0 events, expected 3"
            , "  #!/bin/sh", "  echo installed" ]
        failsSaying "GET http://127.0.0.1:PORT/slow\n[Configs]\nevents: 3\ntimeout: 200ms\n"
            [ "error: GET http://127.0.0.1:PORT/slow: the response wasn't complete within 200ms ([Configs] timeout)" ]

    , testCase "[Configs] events: an unexpected status is the only problem" $
        failsSaying "GET http://127.0.0.1:PORT/missing\n[Configs]\nevents: 3\n"
            [ "error: GET http://127.0.0.1:PORT/missing: got 404 Not Found, expected 200", "  echo not-found" ]

    , testCase "an unexpected status says what came back, with the body" $
        failsSaying "GET http://127.0.0.1:PORT/missing\n"
            [ "error: GET http://127.0.0.1:PORT/missing: got 404 Not Found, expected 200", "  echo not-found" ]

    , testCase "every failed check is named, by item name, and the body shown once" $
        failsSaying "\"it\"\nGET http://127.0.0.1:PORT/script\nHTTP 200\nX-No: 1\n[Asserts]\n>1 == 2\n"
            [ "error: \"it\" (GET http://127.0.0.1:PORT/script): response header X-No is missing, expected \"1\""
            , "error: \"it\" (GET http://127.0.0.1:PORT/script): this assert isn't true: >1 == 2"
            , "  #!/bin/sh", "  echo installed" ]

    , testCase "an invalid URL is an error with a message" $
        failsSaying "GET http://127.0.0.1:PORT/?q=[2]\n"
            [ "error: GET http://127.0.0.1:PORT/?q=[2]: invalid URL \"http://127.0.0.1:PORT/?q=[2]\": Invalid URL (nothing was sent; write special characters percent-encoded, such as %5B for [)" ]

    , testCase "multipart names are sent as written, with a double quote escaped" $
        withServer $ \port -> do
            got <- fetch port "POST http://127.0.0.1:PORT/raw\n[MultipartFormData]\nuser[avatar]: x\na\"b.c: y\n"
            let names = [ BS.takeWhile (/= 13) (BS.drop 5 (snd (BS.breakSubstring "name=" l)))
                        | l <- maybe [] (BS.split 10 . BL.toStrict) got, "Content-Disposition" `BS.isPrefixOf` l ]
            assertEqual "names" ["\"user[avatar]\"", "\"a%22b.c\""] names

    , testCase "a multipart request keeps the script's method" $
        withServer $ \port -> do
            got <- fetch port "PUT http://127.0.0.1:PORT/raw\n[MultipartFormData]\na: x\n"
            assertEqual "body" (Just "put") got

    , testCase "a missing multipart file is one line, without a backtrace" $
        failsSaying "POST http://127.0.0.1:PORT/\n[MultipartFormData]\nf: file,no-such.txt\n"
            [ "error: no-such.txt: withBinaryFile: does not exist (No such file or directory)" ]
    ]

-- | The script gives no body and prints exactly these lines to stderr.
failsSaying :: String -> [String] -> Assertion
failsSaying src expected = withServer $ \port -> do
    (got, _, _, err) <- withStderrCaptured ((\b -> (b, (), ())) <$> fetch port src)
    assertEqual "body" Nothing got
    assertEqual "stderr" (map (replaceStr "PORT" (show port)) expected) (lines err)

scriptBody :: BL.ByteString
scriptBody = "#!/bin/sh\necho installed\n"

binBody :: BL.ByteString
binBody = BL.pack [0 .. 255]

fetch :: Int -> String -> IO (Maybe BL.ByteString)
fetch port src = compiled port src >>= fetchBody defaultRunInputs

compiled :: Int -> String -> IO Script
compiled port src = do
    parsed <- analyze (snippet (Text.pack (replaceStr "PORT" (show port) src)))
    either (\e -> assertFailure ("fixture does not parse: " ++ Text.unpack e)) pure parsed

-- | A fresh database (so "no runs row" means this test's) and the fixture server.
withServer :: (Int -> IO a) -> IO a
withServer act = withTestDb False $ testWithApplication (S.scottyApp app) act
  where
    app = do
        S.get "/script" $ S.raw scriptBody
        S.get "/bin" $ S.raw binBody
        S.get "/slow" $ liftIO (threadDelay 2000000) >> S.text "late"
        S.get "/drip" $ S.stream $ \write flush ->
            write "a" >> flush >> threadDelay 2000000 >> write "b"
        S.get "/events" $ do
            accept <- lookup "Accept-Encoding" . Wai.requestHeaders <$> S.request
            S.setHeader "Content-Type" "text/event-stream"
            S.stream $ \write flush -> do
                write (": hi\n\ndata: accept=" <> maybe "none" byteString accept <> "\n\n") >> flush
                forM_ [2 :: Int ..] $ \n -> do
                    threadDelay 20000
                    write ("data: " <> intDec n <> "\n\n") >> flush
        S.get "/quiet" $ S.stream $ \write flush ->
            write "data: only\n\n" >> flush >> threadDelay 2000000
        S.get "/headers" $ do
            hs <- Wai.requestHeaders <$> S.request
            S.raw (BL.fromStrict (BS.intercalate "," (sort (map (CI.foldedCase . fst) hs))))
        S.put "/raw" $ S.raw "put"
        S.post "/raw" $ S.body >>= S.raw
        S.get "/redir" $ S.redirect "/script"
        S.get "/missing" $ S.status status404 >> S.raw "echo not-found\n"

-- | A server that answers every connection with @reply@ and closes it, for
-- responses warp won't send: bodies cut short.
withRawServer :: BS.ByteString -> (Int -> IO a) -> IO a
withRawServer reply act = withTestDb False $
    bracket open N.close $ \sock -> do
        port <- fromIntegral <$> N.socketPort sock
        bracket (forkIO (serve sock)) killThread (const (act port))
  where
    open = do
        sock <- N.socket N.AF_INET N.Stream N.defaultProtocol
        N.setSocketOption sock N.ReuseAddr 1
        N.bind sock (N.SockAddrInet 0 (N.tupleToHostAddress (127, 0, 0, 1)))
        N.listen sock 8
        pure sock
    serve sock = forever $ do
        (conn, _) <- N.accept sock
        void $ forkIO $ do
            _ <- NBS.recv conn 4096
            NBS.sendAll conn reply
            N.close conn

shortBody :: BS.ByteString
shortBody = "HTTP/1.1 200 OK\r\nContent-Length: 1000\r\n\r\necho partial\n"

cutChunked :: BS.ByteString
cutChunked = "HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\n\r\ne\r\necho partial\n\r\n"
