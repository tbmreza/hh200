{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Which HTTPS servers hh200 trusts, with @--cacert@, @--insecure@ and neither,
-- and how a refusal reads. The certificates are in test/fixtures/tls.
module TlsSpec (spec) where

import           Control.Concurrent (forkIO, killThread)
import           Control.Exception (SomeException, bracket, toException, try)
import           Control.Monad (forever)
import           Data.List (isInfixOf, isPrefixOf)
import qualified Data.Text as Text
import qualified Network.HTTP.Client as HC
import qualified Network.Socket as NS
import qualified Network.Socket.ByteString as NBS
import qualified Network.TLS as TLS
import qualified Network.Wai.Handler.Warp as Warp
import qualified Network.Wai.Handler.WarpTLS as WarpTLS
import           System.FilePath ((</>))
import           Test.Tasty
import           Test.Tasty.HUnit
import qualified Web.Scotty as S

import           Hh200.Execution (describeHttpException)
import qualified Hh200.Http as Http
import           Hh200.Inputs (RunInputs (..), defaultRunInputs)
import           Support.Script (compiledAt, loopbackSocket)
import           Support.Verdict (Outcome (..), fixtureApp, outcomeOf)

spec :: TestTree
spec = testGroup "TLS"
  [ testCase "a server whose CA isn't trusted is refused, and says why" $ do
      (o, msg) <- runTls Http.defaultTlsOptions "server" getJson
      assertEqual "outcome" HttpErr o
      assertBool ("unknown CA, got: " ++ msg) ("certificate has unknown CA" `isInfixOf` msg)
  , testCase "--cacert trusts the CA; the request succeeds" $ do
      (o, msg) <- runTls trustCa "server" getJson
      assertEqual ("outcome (" ++ msg ++ ")") Ok o
  , testCase "--cacert works with the host name too" $ do
      (o, msg) <- runTls trustCa "server" "GET https://localhost:PORT/json\nHTTP 200\n{\"a\": 1}\n"
      assertEqual ("outcome (" ++ msg ++ ")") Ok o
  , testCase "--cacert still checks the host name against the certificate" $ do
      (o, msg) <- runTls trustCa "other" getJson
      assertEqual "outcome" HttpErr o
      assertBool ("a name mismatch, got: " ++ msg) ("NameMismatch" `isInfixOf` msg)
  , testCase "--insecure accepts an untrusted certificate" $ do
      (o, msg) <- runTls Http.defaultTlsOptions { Http.tlsInsecure = True } "other" getJson
      assertEqual ("outcome (" ++ msg ++ ")") Ok o
  , testCase "--insecure warns; the default doesn't" $ do
      assertBool "warns" (not (null (Http.tlsWarnings Http.defaultTlsOptions { Http.tlsInsecure = True })))
      assertEqual "quiet by default" [] (Http.tlsWarnings Http.defaultTlsOptions)
  , testCase "a --cacert path without certificates is a readable error" $ do
      missing <- Http.loadCaStore (tlsFixture "nope.pem")
      notPem <- Http.loadCaStore (tlsFixture "README.md")
      ok <- Http.loadCaStore (tlsFixture "ca.pem")
      assertBool "missing file" (either ("nope.pem" `Text.isInfixOf`) (const False) missing)
      assertBool "not PEM" (either ("README.md" `Text.isInfixOf`) (const False) notPem)
      assertBool "ca.pem loads" (either (const False) (const True) ok)
  , testCase "a bad --cacert fails each manager a factory makes, not the factory" $ do
      newMgr <- Http.managerFactory Http.defaultTlsOptions { Http.tlsCaCerts = [tlsFixture "nope.pem"] }
      first <- try newMgr
      second <- try newMgr
      let names (r :: Either SomeException Http.Manager) = either (("nope.pem" `isInfixOf`) . show) (const False) r
      assertBool "the first manager fails, naming the path" (names first)
      assertBool "so does the next" (names second)
  , testCase "https:// speaks TLS: against a plain-HTTP server it is a TLS error" $ do
      (o, msg) <- plainHttpServer $ \port -> run Http.defaultTlsOptions port getJson
      assertEqual "outcome" HttpErr o
      assertBool ("a TLS failure, got: " ++ msg) ("TLS: " `isPrefixOf` msg)
  , testCase "an expired certificate reads as such" $ do
      req <- HC.parseRequest "https://127.0.0.1:1/"
      let expired = TLS.HandshakeFailed (TLS.Error_Protocol "certificate has expired" TLS.CertificateExpired)
      describeHttpException (HC.HttpExceptionRequest req (HC.InternalException (toException expired)))
          @?= "TLS: handshake failed: certificate has expired"
  ]
  where
    trustCa = Http.defaultTlsOptions { Http.tlsCaCerts = [tlsFixture "ca.pem"] }
    getJson = "GET https://127.0.0.1:PORT/json\nHTTP 200\n{\"a\": 1}\n"

-- | Run a script with these options; the outcome, and the message if a request failed.
run :: Http.TlsOptions -> Int -> String -> IO (Outcome, String)
run opts port src = compiledAt port src >>= outcomeOf defaultRunInputs { riTls = opts }

-- | 'run' against 'fixtureApp' served with the named certificate.
runTls :: Http.TlsOptions -> String -> String -> IO (Outcome, String)
runTls opts cert src = withTlsServer cert $ \port -> run opts port src

tlsFixture :: FilePath -> FilePath
tlsFixture name = "test/fixtures/tls" </> name

-- | Serve 'fixtureApp' over HTTPS on 127.0.0.1 with the named certificate
-- (@server@ for localhost/127.0.0.1, @other@ for other.test).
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
