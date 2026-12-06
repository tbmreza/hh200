module Hh200.Http
    where

import qualified Network.HTTP.Client as HC
import qualified Network.HTTP.Client.TLS as HCT
import qualified Network.Connection as NC
import qualified Network.TLS as TLS
import           Data.X509.CertificateStore (CertificateStore, readCertificateStore)
import           System.X509 (getSystemCertificateStore)
import           Network.HTTP.Types.Status (Status)
import           Network.HTTP.Types.Header (HeaderName, ResponseHeaders)
import qualified Data.ByteString.Lazy as LBS
import qualified Data.ByteString.Char8 as BS

-- Guessed (any benchmark results will validate or override) criteria for
-- Manager sharing:
-- 1. Unchanging hosts: fully analyzed hhs script can tell when to instantiate
--                      new Manager.
-- 2. Load test mode
-- ??: housekeep warnings; a good prompt for claude code to refactor current Http backend module that I have to such record of closures
type Manager = HC.Manager
type Request = HC.Request
type Response = HC.Response LBS.ByteString
type RequestBody = HC.RequestBody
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

-- | A manager for both @http://@ and @https://@. Create one per worker and
-- keep it for the worker's lifetime: it pools connections, so later
-- iterations skip the TCP and TLS handshakes.
--
-- Throws 'userError' if a @--cacert@ path holds no certificates; check the
-- options with 'loadCaStore' first to report that before a run starts.
newManager :: TlsOptions -> IO Manager
newManager opts = HC.newManager =<< managerSettings opts

managerSettings :: TlsOptions -> IO HC.ManagerSettings
managerSettings opts
    | tlsInsecure opts =
        pure (HCT.mkManagerSettings (NC.TLSSettingsSimple True False False TLS.defaultSupported) Nothing)
    | null (tlsCaCerts opts) = pure HCT.tlsManagerSettings
    | otherwise = do
        system <- getSystemCertificateStore
        extra <- mapM (\p -> either (ioError . userError) pure =<< loadCaStore p) (tlsCaCerts opts)
        -- crypton-connection fills in the server name per connection, so the
        -- hostname is still checked against the certificate.
        let params = (TLS.defaultParamsClient "" "")
                { TLS.clientSupported = TLS.defaultSupported
                , TLS.clientShared = TLS.defaultShared { TLS.sharedCAStore = system <> mconcat extra }
                }
        pure (HCT.mkManagerSettings (NC.TLSSettings params) Nothing)

-- | Read a @--cacert@ path: a PEM file (one or more certificates) or a
-- directory of them.
loadCaStore :: FilePath -> IO (Either String CertificateStore)
loadCaStore path = maybe (Left msg) Right <$> readCertificateStore path
  where msg = "--cacert " ++ path ++ ": no PEM certificates found (missing file, or not PEM?)"

-- | What to tell the user before a run with these options. Today: a warning
-- for --insecure.
tlsWarnings :: TlsOptions -> [String]
tlsWarnings opts =
    [ "warning: --insecure: TLS certificates are not verified; anyone in the path can impersonate the server"
    | tlsInsecure opts ]

closeManager :: Manager -> IO ()
closeManager = HC.closeManager

parseRequest :: String -> IO Request
parseRequest = HC.parseRequest

httpLbs :: Request -> Manager -> IO Response
httpLbs = HC.httpLbs

getStatus :: Response -> Status
getStatus = HC.responseStatus

getBody :: Response -> LBS.ByteString
getBody = HC.responseBody

getHeaders :: Response -> ResponseHeaders
getHeaders = HC.responseHeaders

getCookieJar :: Response -> HC.CookieJar
getCookieJar = HC.responseCookieJar
