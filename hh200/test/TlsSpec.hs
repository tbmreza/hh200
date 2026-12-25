{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Which HTTPS servers hh200 trusts, with @--cacert@, @--insecure@ and neither,
-- and how a refusal reads. The certificates are in test/fixtures/tls.
module TlsSpec (spec) where

import           Control.Concurrent (forkIO, killThread)
import           Control.Exception (SomeException, bracket, try)
import           Control.Monad (forever)
import           Data.List (isInfixOf, isPrefixOf)
import qualified Data.Text as Text
import qualified Network.Socket as NS
import qualified Network.Socket.ByteString as NBS
import qualified Network.Wai.Handler.Warp as Warp
import qualified Network.Wai.Handler.WarpTLS as WarpTLS
import           System.FilePath ((</>))
import           Test.Tasty
import           Test.Tasty.HUnit
import qualified Web.Scotty as S

import qualified Hh200.Http as Http
import           Hh200.Inputs (RunInputs (..), defaultRunInputs)
import           Support.Script (compiledAt, loopbackSocket)
import           Support.Verdict (Outcome (..), fixtureApp, outcomeOf)

spec :: TestTree
spec = testGroup "TLS"
  [ testGroup "which servers are trusted"
      [ trusts "a CA given with --cacert" withCa "server" "127.0.0.1"
      , trusts "the same, by host name" withCa "server" "localhost"
      , trusts "any certificate, with --insecure" insecure "wrong-host" "127.0.0.1"
      , refuses "an unknown CA" Http.defaultTlsOptions "server" "127.0.0.1" "certificate has unknown CA"
      , refuses "another host's certificate, even with --cacert" withCa "wrong-host" "127.0.0.1" "NameMismatch"
      , refuses "an expired certificate, even with --cacert" withCa "expired" "127.0.0.1" "certificate has expired"
      ]
  , testGroup "what the user is told"
      [ testCase "https:// to a plain-HTTP server is a TLS error" $ do
          (o, msg) <- plainHttpServer $ \port -> get Http.defaultTlsOptions "127.0.0.1" port
          assertEqual "outcome" HttpErr o
          assertBool ("a TLS failure, got: " ++ msg) ("TLS: " `isPrefixOf` msg)
      , testCase "--insecure has a warning; the default doesn't" $ do
          assertBool "warns" (not (null (Http.tlsWarnings insecure)))
          assertEqual "quiet by default" [] (Http.tlsWarnings Http.defaultTlsOptions)
      ]
  , testGroup "a --cacert file that can't be used"
      [ testCase "missing or without certificates, it is named in the error" $ do
          missing <- Http.loadCaStore (tlsFixture "nope.pem")
          notPem <- Http.loadCaStore (tlsFixture "README.md")
          ok <- Http.loadCaStore (tlsFixture "ca.pem")
          assertBool "missing file" (either ("nope.pem" `Text.isInfixOf`) (const False) missing)
          assertBool "not PEM" (either ("README.md" `Text.isInfixOf`) (const False) notPem)
          assertBool "ca.pem loads" (either (const False) (const True) ok)
      , testCase "it fails each manager a factory makes, not the factory" $ do
          newMgr <- Http.managerFactory Http.defaultTlsOptions { Http.tlsCaCerts = [tlsFixture "nope.pem"] }
          first <- try newMgr
          second <- try newMgr
          let names (r :: Either SomeException Http.Manager) = either (("nope.pem" `isInfixOf`) . show) (const False) r
          assertBool "the first manager fails, naming the path" (names first)
          assertBool "so does the next" (names second)
      ]
  ]
  where
    withCa = Http.defaultTlsOptions { Http.tlsCaCerts = [tlsFixture "ca.pem"] }
    insecure = Http.defaultTlsOptions { Http.tlsInsecure = True }

-- | With these options, a request to this host succeeds when the server there
-- has the named certificate.
trusts :: String -> Http.TlsOptions -> String -> String -> TestTree
trusts name opts cert host = testCase ("trusted: " ++ name) $ do
    (o, msg) <- withTlsServer cert (get opts host)
    assertEqual ("outcome (" ++ msg ++ ")") Ok o

-- | The request fails, with this reason in the message.
refuses :: String -> Http.TlsOptions -> String -> String -> String -> TestTree
refuses name opts cert host reason = testCase ("refused: " ++ name) $ do
    (o, msg) <- withTlsServer cert (get opts host)
    assertEqual "outcome" HttpErr o
    assertBool (show reason ++ " in: " ++ msg) (reason `isInfixOf` msg)

-- | Request a page over HTTPS; the outcome, and the message if that failed.
get :: Http.TlsOptions -> String -> Int -> IO (Outcome, String)
get opts host port = do
    script <- compiledAt port ("GET https://" ++ host ++ ":PORT/json\nHTTP 200\n{\"a\": 1}\n")
    outcomeOf defaultRunInputs { riTls = opts } script

tlsFixture :: FilePath -> FilePath
tlsFixture name = "test/fixtures/tls" </> name

-- | Serve 'fixtureApp' over HTTPS on 127.0.0.1 with the named certificate.
withTlsServer :: String -> (Int -> IO a) -> IO a
withTlsServer cert k = do
    app <- S.scottyApp fixtureApp
    (port, sock) <- Warp.openFreePort
    let tls = WarpTLS.tlsSettings (tlsFixture (cert ++ ".pem")) (tlsFixture (cert ++ ".key"))
        -- Rejected handshakes are the point of some tests; keep the server quiet.
        settings = Warp.setOnException (\_ _ -> pure ()) (Warp.setPort port Warp.defaultSettings)
    bracket (forkIO (WarpTLS.runTLSSocket tls settings sock app)) (\t -> killThread t >> NS.close sock)
        (\_ -> k port)

-- | A server that answers every connection with a plain-HTTP response at once,
-- without reading: what an @https://@ URL pointed at an HTTP port meets.
plainHttpServer :: (Int -> IO a) -> IO a
plainHttpServer k = loopbackSocket $ \sock port -> do
    NS.listen sock 8
    bracket (forkIO (forever (serve sock))) killThread (const (k port))
  where
    serve sock = do
        (conn, _) <- NS.accept sock
        NBS.sendAll conn "HTTP/1.1 400 Bad Request\r\nContent-Length: 0\r\nConnection: close\r\n\r\n"
        NS.close conn
