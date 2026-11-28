{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TemplateHaskell #-}

module Hh200.Dashboard
  ( startServer
  , dashboardRoutes
  , controlSocketPath
  , controlSocketWriter
  ) where


import           Control.Concurrent (threadDelay)
import           Control.Monad (forever, unless)
import           Control.Monad.IO.Class (liftIO)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as B
import qualified Data.ByteString.Lazy as BL
import           Data.Aeson (object, encode, (.=), eitherDecode, Value(..))
import           Data.FileEmbed (embedDir, embedFile, makeRelativeToProject)
import qualified Data.HashMap.Strict as HM
import           Data.Text (Text, unpack)
import qualified Data.Text as Text
import           Network.HTTP.Types.Header (hContentType)
import           Network.HTTP.Types.Method (methodGet, methodHead)
import           Network.HTTP.Types.Status (status200, status404, status400, status409, status422, status500)
import           Network.Mime (defaultMimeLookup)
import qualified Network.Wai as Wai
import           System.Environment (lookupEnv)
import           Web.Scotty (ScottyM, scotty, regex, pathParam)
import qualified Web.Scotty as Server

import           Hh200.Control (controlSocketPath, controlSocketWriter)
import           Hh200.Database (initDb, listRuns, getRunById, getLatestRunningRun, listRequestsByRun)
import           Hh200.Runner (StartError (..), runPlan, startRun)

--------------------------------------------------------------------------------
-- Dashboard server
--------------------------------------------------------------------------------
-- -- Frontend-initiated
-- GET /api/runs           List runs from SQLite
-- GET /api/runs/live      In-progress run at the time being (not implemented)
-- GET /api/runs/:runId    Completed run detail (not implemented)
--
-- -- Backend-initiated
-- GET /sse                SSE stream for live data
-- GET /api/sse            SSE stream for live data
--
-- -- Browse mode
-- POST /sig               Receives pause/resume/stop, forwards to UDS
-- GET /*                  SvelteKit static SPA

startServer :: String -> IO ()
startServer portStr = do
    isDev <- fmap (== Just "1") (lookupEnv "DEV")
    let port = read portStr :: Int
    putStrLn $ "hh200 dashboard listening on http://localhost:" ++ show port
    scotty port (dashboardRoutes isDev)

-- | The dashboard's WAI route table, parameterized by dev mode so tests can
-- exercise both the static-file (prod) and no-static-file (dev) behavior.
dashboardRoutes :: Bool -> ScottyM ()
dashboardRoutes isDev = do
    unless isDev $
        Server.middleware embeddedStatic

    Server.get "/api/runs" $ do
        conn <- liftIO initDb
        rows <- liftIO $ listRuns conn
        Server.json $ object ["runs" .= rows]

    Server.get "/api/runs/live" $ do
        conn <- liftIO initDb
        mLatest <- liftIO $ getLatestRunningRun conn
        case mLatest of
            Left err -> do
                Server.status status404
                Server.json $ object ["error" .= unpack err]
            Right Nothing ->
                Server.json $ object ["run" .= Null, "state" .= ("running" :: String)]
            Right (Just row) ->
                Server.json $ object ["run" .= row, "state" .= ("running" :: String)]

    Server.get "/api/runs/:runId" $ do
        conn <- liftIO initDb
        runId :: Int <- pathParam "runId"
        result <- liftIO $ getRunById conn (fromIntegral runId)
        case result of
            Left err -> do
                Server.status status404
                Server.json $ object ["error" .= unpack err]
            Right row -> do
                reqs <- liftIO $ listRequestsByRun conn (fromIntegral runId)
                case reqs of
                    Left err -> do
                        Server.status status500
                        Server.json $ object ["error" .= unpack err]
                    Right rs ->
                        Server.json $ object
                            [ "run" .= row
                            , "requests" .= rs
                            ]

    Server.post "/api/run/plan" $ do
        body <- Server.body
        case eitherDecode body of
            Left err -> do
                Server.status status400
                Server.json $ object ["error" .= (err :: String)]
            Right req -> Server.json =<< liftIO (runPlan req)

    Server.post "/api/run" $ do
        body <- Server.body
        case eitherDecode body of
            Left err -> do
                Server.status status400
                Server.json $ object ["error" .= (err :: String)]
            Right req -> do
                result <- liftIO $ startRun req
                case result of
                    Left StartConflict -> do
                        Server.status status409
                        Server.json $ object ["error" .= ("a run is already in progress" :: String)]
                    Left (StartRejected e) -> do
                        Server.status status422
                        Server.json $ object ["error" .= e]
                    Right runId ->
                        Server.json $ object ["id" .= runId]

    Server.post "/api/sig" $ do
        body :: BL.ByteString <- Server.body

        path <- liftIO controlSocketPath
        liftIO $ controlSocketWriter path body

        Server.json $ object ["ok" .= ((show body) :: String)]

    -- Server.get "/sse" $ do
    Server.get "/api/sse" $ do
        Server.setHeader "Content-Type" "text/event-stream"
        Server.setHeader "Cache-Control" "no-cache"
        -- ??: type Event = NoNews | NewRow | UpdateRow
        Server.stream $ \send flush -> forever $ do
            let evt = object
                    [ "nested" .= (object ["inner" .= (1 :: Int)])
                    , "float" .= (1.5 :: Double)
                    , "array" .= ([1, 2, 3] :: [Int])
                    , "string" .= ("hello" :: String)
                    , "bool" .= True
                    ]
                frame = "data: " <> encode evt <> "\n\n"
            send (B.lazyByteString frame)
            flush
            threadDelay 2000000  -- one event every 2 s

    -- Catch-all GET for SvelteKit pages routes.
    Server.get (regex "(.*)") $
        unless isDev $ do
            Server.setHeader "Content-Type" "text/html; charset=utf-8"
            Server.raw (BL.fromStrict spaIndex)

--------------------------------------------------------------------------------
-- The SPA, embedded
--------------------------------------------------------------------------------
-- The SvelteKit build (`npm run upstream` in `live/`) lands in `hh200/min/` and
-- is compiled into the binary, so the dashboard works whatever directory it is
-- started from. GHC tracks each embedded file, so changing one rebuilds this
-- module; if a rebuild misses files the frontend build added, touch this file.

-- | Every file under @min/@, keyed by its path relative to it
-- (@_app/version.json@).
spaFiles :: HM.HashMap Text BS.ByteString
spaFiles = HM.fromList
    [ (Text.pack path, bytes) | (path, bytes) <- $(makeRelativeToProject "min" >>= embedDir) ]

-- | The SPA's fallback page, served for every GET that is neither a file
-- under @min/@ nor an API route.
spaIndex :: BS.ByteString
spaIndex = $(makeRelativeToProject "min/200.html" >>= embedFile)

-- | Answer a GET or HEAD for a file under @min/@ from 'spaFiles', with a
-- content type from its extension, and pass every other request on. Only
-- exact paths match, so @..@ segments can't reach outside the embedded tree.
embeddedStatic :: Wai.Middleware
embeddedStatic app req respond
    | Wai.requestMethod req `elem` [methodGet, methodHead]
    , Just bytes <- HM.lookup path spaFiles
    = respond $ Wai.responseLBS status200 [(hContentType, defaultMimeLookup path)] (BL.fromStrict bytes)
    | otherwise = app req respond
  where
    path = Text.intercalate "/" (Wai.pathInfo req)
