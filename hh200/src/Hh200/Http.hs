{-# LANGUAGE OverloadedStrings #-}
-- | The HTTP client behind every request a run sends: TLS options, and the
-- managers (connection pools) the virtual users send through.
module Hh200.Http
  ( Manager
  , Request
  , Response
  , HttpException
  , TlsOptions (..)
  , defaultTlsOptions
  , managerFactory
  , newManager
  , loadCaStore
  , tlsWarnings
  , httpLbs
  , withResponse
  , getStatus
  ) where

import           Control.Exception (SomeException, throwIO, try)
import           Control.Monad (join)
import qualified Network.HTTP.Client as HC
import qualified Network.HTTP.Client.Internal as HCI (getRedirectedRequest)
import qualified Network.HTTP.Client.TLS as HCT
import qualified Network.Connection as NC
import qualified Network.TLS as TLS
import           Data.X509.CertificateStore (CertificateStore, readCertificateStore)
import           System.X509 (getSystemCertificateStore)
import           Network.HTTP.Types.Status (Status, statusCode)
import qualified Data.ByteString.Lazy as LBS
import           Data.Text (Text)
import qualified Data.Text as Text

type Manager = HC.Manager
type Request = HC.Request
type Response = HC.Response LBS.ByteString
type HttpException = HC.HttpException

-- | How HTTPS decides whether to trust a server.
data TlsOptions = TlsOptions
    { tlsCaCerts  :: [FilePath]
      -- ^ @--cacert@: extra CAs (a PEM bundle or a directory of PEM files),
      -- trusted on top of the system store.
    , tlsInsecure :: Bool
      -- ^ @--insecure@: accept any certificate. Still encrypted, but anyone
      -- in the path can impersonate the server.
    } deriving (Show, Eq)

-- | Verify against the system CA store only.
defaultTlsOptions :: TlsOptions
defaultTlsOptions = TlsOptions { tlsCaCerts = [], tlsInsecure = False }

-- | Load the TLS options once and return an action that makes managers for
-- both @http://@ and @https://@ from them. Give each worker its own manager
-- and keep it for the worker's lifetime: it pools connections, so later
-- iterations skip the TCP and TLS handshakes.
--
-- Make one factory per run, not per worker: loading parses the whole system
-- CA store, and a manager made by 'HC.newManager' on its own keeps a private
-- copy (about 1.5 MB, and 14 ms to parse). The managers from one factory share
-- one store.
--
-- Doesn't throw. If a @--cacert@ path holds no certificates, every manager it
-- makes throws 'userError' instead; check the options with 'loadCaStore'
-- first to report that before a run starts.
managerFactory :: TlsOptions -> IO (IO Manager)
managerFactory opts = do
    loaded <- try (managerSettings opts) :: IO (Either SomeException HC.ManagerSettings)
    pure (either throwIO HC.newManager loaded)

-- | One manager, for a one-off request. Throws like the managers from
-- 'managerFactory'.
newManager :: TlsOptions -> IO Manager
newManager opts = do
    make <- managerFactory opts
    make

managerSettings :: TlsOptions -> IO HC.ManagerSettings
managerSettings opts
    | tlsInsecure opts = withContext (NC.TLSSettingsSimple True False False TLS.defaultSupported)
    | null (tlsCaCerts opts) = withContext (NC.TLSSettingsSimple False False False TLS.defaultSupported)
    | otherwise = do
        system <- getSystemCertificateStore
        extra <- mapM (\p -> either (ioError . userError . Text.unpack) pure =<< loadCaStore p) (tlsCaCerts opts)
        -- crypton-connection fills in the server name per connection, so the
        -- hostname is still checked against the certificate.
        let params = (TLS.defaultParamsClient "" "")
                { TLS.clientSupported = TLS.defaultSupported
                , TLS.clientShared = TLS.defaultShared { TLS.sharedCAStore = system <> mconcat extra }
                }
        withContext (NC.TLSSettings params)
  where
    -- The context holds the system CA store, loaded here once. Without one,
    -- http-client-tls loads a fresh store for every manager.
    withContext tls = do
        context <- NC.initConnectionContext
        pure (HCT.mkManagerSettingsContext (Just context) tls Nothing)

-- | Read a @--cacert@ path: a PEM file (one or more certificates) or a
-- directory of them.
loadCaStore :: FilePath -> IO (Either Text CertificateStore)
loadCaStore path = maybe (Left msg) Right <$> readCertificateStore path
  where msg = "--cacert " <> Text.pack path <> ": no PEM certificates found (missing file, or not PEM?)"

-- | What to tell the user before a run with these options. Today: a warning
-- for --insecure.
tlsWarnings :: TlsOptions -> [Text]
tlsWarnings opts =
    [ "warning: --insecure: TLS certificates are not verified; anyone in the path can impersonate the server"
    | tlsInsecure opts ]

httpLbs :: Request -> Manager -> IO Response
httpLbs req manager = withResponse req manager $ \resp ->
    (\chunks -> LBS.fromChunks chunks <$ resp) <$> HC.brConsume (HC.responseBody resp)

-- | Send a request, following redirects, and use the response while its body
-- arrives.
--
-- http-client turns any method into a GET on a 302, so a redirected PUT would
-- pass without updating anything. Only POST may change that way (RFC 9110,
-- 15.4.3), so for the other methods the redirects are followed here.
withResponse :: Request -> Manager -> (HC.Response HC.BodyReader -> IO a) -> IO a
withResponse req manager use
    | HC.method req `elem` ["GET", "POST"] = HC.withResponse req manager use
    | otherwise = go (HC.redirectCount req) req { HC.redirectCount = 0 }
  where
    go left r = join $ HC.withResponse r manager $ \resp -> case redirected r resp of
        Just next | HC.redirectCount req > 0 ->
            if left <= 0
                then throwIO (HC.HttpExceptionRequest req (HC.TooManyRedirects []))
                else do
                    -- A short body is read, so the connection can be reused.
                    _ <- HC.brReadSome (HC.responseBody resp) 1024
                    pure (go (left - 1) next)
        _ -> pure <$> use resp

    redirected r resp = keepMethod <$>
        HCI.getRedirectedRequest req r (HC.responseHeaders resp) (HC.responseCookieJar resp) code
      where
        code = statusCode (HC.responseStatus resp)
        keepMethod next
            | code == 302 || (code == 303 && HC.method r == "HEAD") = next
                { HC.method = HC.method r
                , HC.requestBody = HC.requestBody r
                , HC.requestHeaders = [ h | h@(k, _) <- HC.requestHeaders r, k == "Content-Type" ] ++ HC.requestHeaders next }
            | otherwise = next

getStatus :: Response -> Status
getStatus = HC.responseStatus
