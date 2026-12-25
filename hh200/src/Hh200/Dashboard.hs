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
import           Control.Exception (IOException, bracket, try)
import           Control.Monad (forever, unless)
import           Control.Monad.IO.Class (liftIO)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as B
import qualified Data.ByteString.Char8 as B8
import qualified Data.ByteString.Lazy as BL
import           Data.Aeson (object, encode, (.=), eitherDecode, Value(..))
import           Data.FileEmbed (embedDir, makeRelativeToProject)
import           Data.List (intercalate)
import qualified Data.HashMap.Strict as Map
import           Data.Text (Text, unpack)
import qualified Data.Text as T
import           Network.HTTP.Types.Status (Status, status403, status404, status400, status409, status422, status500)
import           Network.HTTP.Types (hContentType, methodGet, methodHead, status200)
import           Network.Mime (defaultMimeLookup)
import           Network.Wai (Middleware, pathInfo, requestHeaderHost, requestHeaders, requestMethod, responseLBS)
import           Network.Wai.Handler.Warp (setHost, setPort)
import           System.Environment (lookupEnv)
import           Web.Scotty (ActionM, Options (settings), ScottyM, defaultOptions, pathParam, queryParam, regex, scottyOpts)
import qualified Web.Scotty as Server

import           Hh200.Control (controlSocketPath, controlSocketWriter)
import           Hh200.Database (closeDb, initDb, listRuns, getRunById, getLatestRunningRun, getRunScript, listRequestsByRun)
import           Hh200.Questions (AgreeError (..), agPath, agree, getQuestion, listQuestions, runAnswer)
import           Hh200.Runner (StartError (..), runPlan, startRun)

--------------------------------------------------------------------------------
-- Dashboard server
--------------------------------------------------------------------------------
-- -- Frontend-initiated
-- GET /api/runs           List runs from SQLite
-- GET /api/runs/live      In-progress run at the time being (not implemented)
-- GET /api/runs/:runId    A run, its requests, verdict and script
-- GET /api/questions      The .hhs.md documents under the script root
-- GET /api/question?path= One of them, with its runs
--
-- -- Backend-initiated
-- GET /sse                SSE stream for live data
-- GET /api/sse            SSE stream for live data
--
-- -- Browse mode
-- POST /sig               Receives pause/resume/stop, forwards to UDS
-- GET /*                  SvelteKit static SPA

-- | Serve the dashboard to this machine only: it has no login, and it starts
-- runs and reads scripts for whoever asks.
startServer :: Int -> IO ()
startServer port = do
    isDev <- fmap (== Just "1") (lookupEnv "DEV")
    putStrLn $ "hh200 dashboard listening on http://localhost:" ++ show port
    scottyOpts (local defaultOptions) (dashboardRoutes isDev)
  where
    local opts = opts { settings = setHost "127.0.0.1" (setPort port (settings opts)) }

-- | The dashboard's WAI route table, parameterized by dev mode so tests can
-- exercise both the static-file (prod) and no-static-file (dev) behavior.
dashboardRoutes :: Bool -> ScottyM ()
dashboardRoutes isDev = do
    Server.middleware onlyOwnPages
    unless isDev $
        Server.middleware serveEmbedded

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
                Server.json $ object ["run" .= Null, "state" .= ("running" :: Text)]
            Right (Just row) ->
                Server.json $ object ["run" .= row, "state" .= ("running" :: Text)]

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
                    Right rs -> do
                        source <- liftIO $ getRunScript conn (fromIntegral runId)
                        answer <- liftIO $ runAnswer conn source row
                        Server.json $ object $ answer ++
                            [ "script" .= source
                            , "requests" .= rs
                            ]

    Server.get "/api/questions" $
        Server.json =<< liftIO (bracket initDb closeDb listQuestions)

    Server.get "/api/question" $ sendQuestion =<< queryParam "path"

    -- The one route that writes to a document.
    Server.post "/api/question/agree" $ do
        body <- Server.body
        case eitherDecode body of
            Left err -> refuse status400 (T.pack err)
            Right req -> do
                result <- liftIO (agree req)
                case result of
                    Left (NoDocument e) -> refuse status404 e
                    Left (Outdated e) -> refuse status409 e
                    Left (CannotAgree e) -> refuse status422 e
                    Right () -> sendQuestion (agPath req)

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
                        Server.json $ object ["error" .= ("a run is already in progress" :: Text)]
                    Left (StartRejected e) -> do
                        Server.status status422
                        Server.json $ object ["error" .= e]
                    Right runId ->
                        Server.json $ object ["id" .= runId]

    Server.post "/api/sig" $ do
        body :: BL.ByteString <- Server.body

        path <- liftIO controlSocketPath
        sent <- liftIO (try (controlSocketWriter path body) :: IO (Either IOException ()))
        case sent of
            Right () -> Server.json $ object ["ok" .= ((show body) :: String)]
            Left _ -> do
                Server.status status409
                Server.json $ object ["error" .= ("no run is listening: it may have just ended" :: Text)]

    Server.get "/api/sse" $ do
        Server.setHeader "Content-Type" "text/event-stream"
        Server.setHeader "Cache-Control" "no-cache"
        -- ??: type Event = NoNews | NewRow | UpdateRow
        Server.stream $ \send flush -> forever $ do
            let evt = object
                    [ "nested" .= (object ["inner" .= (1 :: Int)])
                    , "float" .= (1.5 :: Double)
                    , "array" .= ([1, 2, 3] :: [Int])
                    , "string" .= ("hello" :: Text)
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

-- | Answer with a document's question, or 404.
sendQuestion :: FilePath -> ActionM ()
sendQuestion path = liftIO (bracket initDb closeDb (`getQuestion` path)) >>= either (refuse status404) Server.json

refuse :: Status -> Text -> ActionM ()
refuse status err = Server.status status >> Server.json (object ["error" .= err])

-- | Refuse what other websites ask of the dashboard. They can reach it through
-- the user's browser, which runs on this machine. A page of theirs sends its
-- own address as the @Origin@; one that points its own host name at 127.0.0.1
-- sends that name as the @Host@.
onlyOwnPages :: Middleware
onlyOwnPages app req respond = case requestHeaderHost req of
    Just host | isLocal host, all (== "http://" <> host) origins -> app req respond
    _ -> respond $ responseLBS status403 [(hContentType, "application/json")] $
            encode (object ["error" .= ("this request didn't come from the dashboard's own page; open it at http://localhost" :: Text)])
  where
    origins = [ value | ("Origin", value) <- requestHeaders req ]
    isLocal host = any (\name -> maybe False isPort (BS.stripPrefix name host)) ["localhost", "127.0.0.1", "[::1]"]
    isPort rest = BS.null rest || (B8.take 1 rest == ":" && B8.all (`elem` ['0' .. '9']) (B8.drop 1 rest))

-- | The SvelteKit build in @min/@, embedded at compile time so the dashboard
-- works from any working directory. Keys are paths relative to @min/@.
spaFiles :: Map.HashMap FilePath BS.ByteString
spaFiles = Map.fromList $(makeRelativeToProject "min" >>= embedDir)

-- | The SPA's fallback page, served for every client-side route.
spaIndex :: BS.ByteString
spaIndex = Map.lookupDefault (error "min/200.html was not embedded") "200.html" spaFiles

-- | Serve a GET or HEAD for a file in the embedded build; pass anything else on.
serveEmbedded :: Middleware
serveEmbedded app req respond
    | requestMethod req `elem` [methodGet, methodHead]
    , not (null segs)
    , Just body <- Map.lookup (intercalate "/" (map T.unpack segs)) spaFiles
    = respond $ responseLBS status200 [(hContentType, defaultMimeLookup (last segs))] (BL.fromStrict body)
    | otherwise = app req respond
  where
    segs = pathInfo req


