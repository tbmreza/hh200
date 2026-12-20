{-# LANGUAGE OverloadedStrings #-}

-- | 'fetchBody', what @hh200 -o PATH@ runs: the last response body, byte for
-- byte, only when every request passed its checks; nothing when a check
-- fails or the body arrives cut short (so @hh200 -o - … | sh@ never runs a
-- partial script); and no run recorded.
module FetchBodySpec (spec) where

import qualified Data.Text as Text
import           Control.Concurrent (forkIO, killThread)
import           Control.Exception (bracket)
import           Control.Monad (forever, void)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import           Network.HTTP.Types.Status (status404)
import           Network.Wai.Handler.Warp (testWithApplication)
import qualified Network.Socket as N
import qualified Network.Socket.ByteString as NBS
import           Test.Tasty
import           Test.Tasty.HUnit
import qualified Web.Scotty as S

import           DashboardSpec (withTestDb)
import           Hh200.Database (closeDb, initDb, listRuns)
import           Hh200.Inputs (defaultRunInputs)
import           Hh200.Runner (fetchBody)
import           Hh200.Scanner (analyze, replaceStr)
import           Hh200.Types (snippet)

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
    ]

scriptBody :: BL.ByteString
scriptBody = "#!/bin/sh\necho installed\n"

binBody :: BL.ByteString
binBody = BL.pack [0 .. 255]

fetch :: Int -> String -> IO (Maybe BL.ByteString)
fetch port src = do
    parsed <- analyze (snippet (Text.pack (replaceStr "PORT" (show port) src)))
    script <- either (\e -> assertFailure ("fixture does not parse: " ++ Text.unpack e) >> fail "unparsed") pure parsed
    fetchBody defaultRunInputs script

-- | A fresh database (so "no runs row" means this test's) and the fixture server.
withServer :: (Int -> IO a) -> IO a
withServer act = withTestDb False $ testWithApplication (S.scottyApp app) act
  where
    app = do
        S.get "/script" $ S.raw scriptBody
        S.get "/bin" $ S.raw binBody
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
