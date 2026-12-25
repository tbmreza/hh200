{-# LANGUAGE OverloadedStrings #-}

-- | A dashboard server, and the requests its page makes.
module Support.Dashboard
  ( withDashboard
  , getLbs
  , postLbs
  , runReq
  ) where

import           Control.Exception (finally)
import           Data.Aeson (encode, object, (.=))
import qualified Data.ByteString.Lazy as BL
import qualified Network.HTTP.Client as HC
import           Network.Wai.Handler.Warp (testWithApplication)
import           Web.Scotty (scottyApp)

import           Hh200.Dashboard (dashboardRoutes)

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

-- | A @POST \/api\/run{,\/plan}@ request body.
runReq :: FilePath -> Int -> Int -> BL.ByteString
runReq script nvu duration =
    encode $ object
        [ "name" .= ("my run" :: String)
        , "script" .= script
        , "nvu" .= nvu
        , "duration" .= duration
        ]
