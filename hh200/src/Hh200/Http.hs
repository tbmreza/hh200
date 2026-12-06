module Hh200.Http
    where

import qualified Network.HTTP.Client as HC
import qualified Network.HTTP.Client.TLS as HCT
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

-- | A manager for both @http://@ and @https://@. HTTPS verifies the server's
-- certificate against the system CA store. Create one per worker and keep it
-- for the worker's lifetime: it pools connections, so later iterations skip
-- the TCP and TLS handshakes.
newManager :: IO Manager
newManager = HC.newManager HCT.tlsManagerSettings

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
