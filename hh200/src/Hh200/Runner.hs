{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DeriveGeneric #-}

-- | Start and pre-flight ("plan") a load run from the dashboard.
--
-- The CLI currently owns run orchestration (see 'Hh200.Cli.goMode' /
-- @testSimple@). This module factors out just enough to launch a run
-- in-process so the dashboard's @POST \/api\/run@ can start one without
-- spawning a subprocess.
module Hh200.Runner
  ( RunRequest (..)
  , StartError (..)
  , runPlan
  , resolveScriptPath
  , scriptRoot
  , startRun
  , ForegroundRun (..)
  , runForeground
  , runLoad
  , fetchBody
  , runOnce
  , defaultRunName
    -- * Runs with an owner (stubs)
  , startRunFrom
  , stopRunFrom
  ) where


import           Control.Applicative ((<|>))
import           Control.Concurrent (forkFinally, forkIO, threadDelay, newEmptyMVar, takeMVar, putMVar, readMVar, tryPutMVar, tryReadMVar, MVar)
import           Control.Concurrent.STM (atomically, check, modifyTVar', newTVarIO, readTVar, readTVarIO, registerDelay, writeTVar, TVar, newTQueueIO, readTQueue, flushTQueue, writeTQueue, TQueue)
import           Control.Monad (forM_, when, replicateM, void)
import           Control.Monad.IO.Class (liftIO)
import           Control.Monad.Trans.Except (ExceptT (..), runExceptT, except, throwE)
import           Data.Aeson (Value, encode, object, (.=), FromJSON (..), withObject, (.:), (.:?), (.!=))
import           Data.Int (Int64)
import           Control.Exception (SomeException, displayException, fromException, throwIO, try)
import           Data.Maybe (fromMaybe, isJust, isNothing)
import           Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TE
import           GHC.Clock (getMonotonicTime)
import           Database.SQLite.Simple (Connection, withTransaction)
import           System.Directory (canonicalizePath, doesFileExist, makeAbsolute)
import           System.Environment (getEnvironment, lookupEnv)
import           System.FilePath (takeDirectory, takeFileName)
import           System.IO (hPutStrLn, stderr)
import           System.Timeout (timeout)

import           Hh200.Control (ControlSignal (..), controlSocketPath, parseControlSignal, startControlListener)
import           Hh200.Database (initDb, closeDb, insertRun, finishRun, saveVerdict, getLatestRunningRun, RunRow (..), RREndTime (..), insertCapturedRequest, CapturedRequest (..), RunOrigin)
import           Hh200.Execution (AssertionFailure (..), CaptureCtx (..), CourierCtx (..), Exchange (..), Reporter, localFault, newReporterWith, plainException, runScriptFinalEnv, wasReported)
import           Hh200.Inputs (seedEnv)
import qualified BEL
import qualified Data.ByteString.Lazy as BL
import qualified Network.HTTP.Client as HC
import           Hh200.Inputs (RunInputs (..), FilePolicy (..), confinedPath, externalVars)
import qualified Hh200.Http as Http
import           Hh200.Scanner (analyzeFile, diagnosticsNamed)
import           Hh200.TokenBucketWorkerPool (courier, courierWith, summarizeSends, RunState (..))
import           Hh200.Verdict (Outcome (..), Results (..), UserEnd (..), Verdict (..), judge, lateAfterMs, showDuration)
import           Hh200.Types (Load (..), Script (..), Diagnostic (..), SrcSpan (..))

-- | A start-run request body. @name@ may be blank; @script@ is a
-- server-side @.hhs@ path; @nvu@/ @duration@ mirror the CLI's @--nvu@ /
-- @--duration@; @rampUp@ is the seconds over which VUs come online linearly
-- (0 = instant, the default).
data RunRequest = RunRequest
  { reqName     :: Text
  , reqScript   :: Text
  , reqNvu      :: Int
  , reqDuration :: Int
  , reqRampUp   :: Int
  } deriving (Show)

instance FromJSON RunRequest where
  parseJSON = withObject "RunRequest" $ \o ->
    RunRequest <$> o .: "name"
               <*> o .: "script"
               <*> o .: "nvu"
               <*> o .: "duration"
               <*> o .:? "rampUp" .!= 0

-- | Why a start request was rejected.
data StartError
  = StartConflict      -- ^ a run is already in progress
  | StartRejected Text -- ^ invalid input / script
  deriving (Show)

-- | Resolve a browser-supplied script path against the configured script root.
-- Rejects paths that escape the root (path traversal / arbitrary reads).
resolveScriptPath :: FilePath -> IO (Either Text FilePath)
resolveScriptPath raw = do
    rootAbs <- scriptRoot
    mPath <- confinedPath (Just rootAbs) rootAbs raw
    pure $ case mPath of
        Just candAbs -> Right candAbs
        Nothing -> Left (Text.pack ("script path escapes script root: " ++ raw))

-- | The directory dashboard runs may read scripts (and files those scripts
-- name) from: @HH200_SCRIPT_ROOT@, or the working directory.
scriptRoot :: IO FilePath
scriptRoot = do
    mRoot <- lookupEnv "HH200_SCRIPT_ROOT"
    makeAbsolute (fromMaybe "." mRoot) >>= canonicalizePath

-- | Pre-flight a run: validate the script and compute what we can foresee.
runPlan :: RunRequest -> IO Value
runPlan req
    | Text.null (reqScript req) = pure $ planInvalid [((1, 1) :: (Int, Int), "script path is required")]
    | otherwise = do
        mPath <- resolveScriptPath (Text.unpack (reqScript req))
        case mPath of
            Left e -> pure $ planInvalid [((1, 1) :: (Int, Int), e)]
            Right path -> do
                exists <- doesFileExist path
                if not exists
                    then pure $ planInvalid [((1, 1) :: (Int, Int), "file not found: " <> Text.pack path)]
                    else do
                        mScript <- analyzeFile path
                        case mScript of
                            Left err -> do
                                content <- Text.pack <$> readFile path
                                diags <- diagnosticsNamed (Text.pack path) content
                                let errs = if null diags
                                        then [((1, 1) :: (Int, Int), err)]
                                        else [ (spanStart (diagSpan d), diagMessage d) | d <- diags ]
                                pure $ planInvalid errs
                            Right (_, script) | Just load <- scriptLoad script -> pure $
                                if overridesLoad req
                                    then planInvalid [((1, 1) :: (Int, Int), loadSaysHow)]
                                    else planOk (loadUsers load) (loadLength load) (Just (loadUsers load * length (callItems script))) (length (callItems script))
                            Right (_, script) ->
                                let n = length (callItems script)
                                    once = reqDuration req <= 0
                                in pure $ planOk (reqNvu req)
                                    (if once then "single-shot" else Text.pack (show (reqDuration req)) <> " seconds")
                                    (if once then Just (max 0 (reqNvu req) * n) else Nothing) n

planInvalid :: [((Int, Int), Text)] -> Value
planInvalid diags = object
    [ "scriptValid" .= False
    , "errors" .= [ object [ "line" .= (l :: Int), "column" .= (c :: Int), "message" .= m ]
                  | ((l, c), m) <- diags ]
    ]

planOk :: Int -> Text -> Maybe Int -> Int -> Value
planOk nvu wallClock requests nCallItems = object
    [ "scriptValid" .= True
    , "errors" .= ([] :: [Value])
    , "inFlightCeiling" .= max 0 nvu
    , "wallClock" .= wallClock
    , "rateLimit" .= object [ "known" .= False, "reason" .= rateReason ]
    , "totalRequests" .= totalRequests
    , "rateLimitSource" .= ("none" :: Text)
    , "callItems" .= nCallItems
    ]
  where
    rateReason :: Text
    rateReason = "resolved from the script header/environment (hh200 analyze), not yet available in the UI"

    totalRequests :: Value
    totalRequests = case requests of
        Just n  -> object [ "known" .= True, "value" .= n ]
        Nothing -> object [ "known" .= False, "reason" .= ("depends on the resolved rate limit" :: Text) ]

-- | Magic values for a freshly-inserted run row.
defaultRunName :: Text
defaultRunName = "default run name"


-- | Pure input validation, preserving the original checks and messages.
validateRequest :: RunRequest -> Either StartError ()
validateRequest req
    | Text.null (reqScript req) = Left (StartRejected "script path is required")
    | reqNvu req <= 0 = Left (StartRejected "nvu must be at least 1")
    | reqDuration req < 0 = Left (StartRejected "duration must be non-negative")
    | reqRampUp req < 0 = Left (StartRejected "rampUp must be non-negative")
    | otherwise = Right ()

-- | Resolve the script path and parse the script, mapping failures to
-- 'StartRejected'.
resolveScript :: RunRequest -> ExceptT StartError IO (FilePath, Text, Script)
resolveScript req = do
    path <- liftEither' StartRejected (resolveScriptPath (Text.unpack (reqScript req)))
    (source, script) <- liftEither' StartRejected (analyzeFile path)
    when (isJust (scriptLoad script) && overridesLoad req) $ throwE (StartRejected loadSaysHow)
    pure (path, source, script)

-- | Whether a request asks for another load than one run of the script, as
-- @--nvu@ and @--duration@ do on the command line.
overridesLoad :: RunRequest -> Bool
overridesLoad req = reqNvu req /= 1 || reqDuration req /= 0 || reqRampUp req /= 0

loadSaysHow :: Text
loadSaysHow = "[Load] says how the script runs: leave users at 1, and duration and ramp-up at 0"

loadLength :: Load -> Text
loadLength load
    | loadWithin load == 0 = "everyone starts at once"
    | otherwise = "everyone starts within " <> showDuration (loadWithin load)

-- | ??: specify the why and the when of ensuring no active runs.
ensureNoActiveRun :: Connection -> ExceptT StartError IO ()
ensureNoActiveRun conn = do
    active <- liftEither' StartRejected (getLatestRunningRun conn)
    case active of
        Just _  -> throwE StartConflict
        Nothing -> pure ()

-- | Insert the @runs@ row and return its id.
insertNewRun :: Connection -> Text -> RunRequest -> FilePath -> FilePath -> ExceptT StartError IO Int64
insertNewRun conn source req path sock =
    liftEither' StartRejected (insertRun conn source (mkRunRow req path sock))

-- | Build the run row from the request, applying the default-name rule.
mkRunRow :: RunRequest -> FilePath -> FilePath -> RunRow
mkRunRow req path sock = RunRow
    { runId = 0
    , runName = if Text.null (reqName req) then defaultRunName else reqName req
    , runScriptPath = Text.pack path
    , runStartedAt = 0
    , runEndedAt = ETStillRunning
    , runStatus = "running"
    , runConcurrency = reqNvu req
    , runRateLimit = 0.0
    , runControlSocket = Text.pack sock
    }

-- | Lift an @IO (Either e a)@ into the 'ExceptT' pipeline, mapping the error.
liftEither' :: (e -> StartError) -> IO (Either e a) -> ExceptT StartError IO a
liftEither' f action = ExceptT (fmap (either (Left . f) Right) action)

-- | Start a run: validate, insert a @runs@ row, then fork the couriers.
-- Returns the new run id. Rejects with 'StartConflict' when a run is already
-- in progress (best-effort: check-then-insert is not atomic).
startRun :: RunRequest -> IO (Either StartError Int64)
startRun req = runExceptT $ do
    except (validateRequest req)
    (path, source, script) <- resolveScript req
    inputs <- liftIO (dashboardRunInputs path)
    case scriptLoad script of
        Just load -> liftEither' StartRejected $ startLoad load ForegroundRun
            { frName = if Text.null (reqName req) then Text.pack (takeFileName path) else reqName req
            , frScriptPath = Text.pack path
            , frSource = source
            , frInputs = inputs
            , frScript = script
            , frNvu = loadUsers load
            , frDuration = 0
            }
        Nothing -> do
            conn <- liftIO initDb
            -- ensureNoActiveRun conn
            sock <- liftIO controlSocketPath
            rid <- insertNewRun conn source req path sock
            liftIO $ launchWorkers conn rid inputs script sock (reqNvu req) (reqDuration req) (reqRampUp req)
            pure rid

-- | 'runLoad' in the background; returns once the run is recorded. A run that
-- can't be recorded doesn't start, as nobody would see its verdict.
startLoad :: Load -> ForegroundRun -> IO (Either Text Int64)
startLoad load fr = do
    started <- newEmptyMVar
    let onRecorded recorded = do
            _ <- tryPutMVar started recorded
            either (throwIO . userError . Text.unpack) (const (pure ())) recorded
    _ <- forkFinally (runLoadWith onRecorded (const (pure ())) fr load) $ \r -> case r of
        Left e -> do
            first <- tryPutMVar started (Left (Text.pack (displayException e)))
            when (not first) $ hPutStrLn stderr ("error: a run ended early: " ++ displayException e)
        Right _ -> pure ()
    takeMVar started

-- | Fork one courier per virtual user (staggered by @rampUp@), a duration timer
-- (timed runs only), and a completion watcher that marks the run @completed@/
-- @failed@.
-- | Inputs for a dashboard run: @HH200_VAR_*@ variables (there is no @--var@
-- here), and files resolved against the script's directory but confined to
-- the script root, so a submitted script can't read files outside it.
dashboardRunInputs :: FilePath -> IO RunInputs
dashboardRunInputs path = do
    environment <- getEnvironment
    root <- scriptRoot
    pure RunInputs
        { riVars = externalVars environment []
        , riFiles = FilePolicy { fpBaseDir = takeDirectory path, fpRoot = Just root }
        , riTls = Http.defaultTlsOptions
        , riVerbose = False
        }

launchWorkers :: Connection -> Int64 -> RunInputs -> Script -> FilePath -> Int -> Int -> Int -> IO ()
launchWorkers conn runId inputs script sock nvu duration rampUp = do
    cue <- newTVarIO Running
    -- Control channel, so the dashboard's /api/sig and MCP reach this run.
    listening <- startControlListener sock $ \msg ->
        case parseControlSignal msg of
            Just SigPause  -> atomically $ writeTVar cue Paused
            Just SigResume -> atomically $ writeTVar cue Running
            Just SigStop   -> atomically $ writeTVar cue Stopped
            Nothing        -> hPutStrLn stderr ("hh200: ignoring control message: " ++ show msg)
    stopListening <- case listening of
        Right stopL -> pure stopL
        Left why -> do
            hPutStrLn stderr ("warning: control socket unavailable for run " ++ show runId
                ++ " (" ++ Text.unpack why ++ "); pause/resume/stop will not reach it")
            pure (pure ())
    drawer <- replicateM nvu newEmptyMVar
    newMgr <- Http.managerFactory (riTls inputs)
    (capCtx, flushCapture) <- startCapture conn runId
    reporter <- newReporterWith (riVerbose inputs)
    forM_ (zip [0 ..] drawer) $ \(workerId, hole) -> do
        _ <- forkIO $ do
            when (workerId > 0) $ threadDelay (staggerMicros (rampUp * 1000000) nvu workerId)
            courier reporter (Just (capCtx workerId)) newMgr inputs script (cue, duration) hole
        pure ()

    when (duration > 0) $ do
        _ <- forkIO $ threadDelay (duration * 1000000) >> atomically (writeTVar cue Stopped)
        pure ()

    _ <- forkIO $ do
        results <- mapM takeMVar drawer
        let failed = or results
        flushCapture
        stopListening
        _ <- finishRun conn runId (if failed then "failed" else "completed")
        pure ()

    pure ()

-- | Microseconds to wait before starting worker @i@ (0-based) of @nvu@, given a
-- total ramp window of @rampUp@ microseconds. 0 when there's nothing to ramp.
staggerMicros :: Int -> Int -> Int -> Int
staggerMicros rampUp nvu i
    | rampUp <= 0 || nvu <= 1 = 0
    | otherwise = (rampUp * i) `div` (nvu - 1)

-- | Start a run's capture writer. Returns the 'CaptureCtx' for a worker id,
-- and an action that writes out everything queued so far and stops the
-- writer.
startCapture :: Connection -> Int64 -> IO (Int -> CaptureCtx, IO ())
startCapture conn rid = do
    queue <- newTQueueIO
    seqTv <- newTVarIO 0
    writerDone <- newEmptyMVar
    _ <- forkIO $ runWriter conn queue writerDone
    let ctx workerId = CaptureCtx { ccQueue = queue, ccRunId = rid, ccWorkerId = workerId, ccSeq = seqTv }
        flush = do
            atomically $ writeTQueue queue Nothing  -- the writer drains, then stops
            takeMVar writerDone
    pure (ctx, flush)

-- | A run started from the command line (@hh200 script.hhs@).
data ForegroundRun = ForegroundRun
  { frName       :: Text
  , frScriptPath :: Text     -- ^ absolute; empty for a @--call@ snippet
  , frSource     :: Text     -- ^ the script as it was read, kept with the run
  , frInputs     :: RunInputs
  , frScript     :: Script
  , frNvu        :: Int
  , frDuration   :: Int      -- ^ seconds; 0 runs the script once per VU
  }

-- | Run a script in the foreground, recorded like a dashboard run: a @runs@
-- row, every request captured, and on the way out the row's final status and
-- @ended_at@. The status is @failed@ if a virtual user failed, @completed@
-- otherwise, or @cancelled@ when the run was stopped (Ctrl+C, the control
-- socket) and a request was still in flight after a short grace period.
--
-- @onStart@ gets the action that stops the run (the CLI binds it to SIGINT).
-- Returns 'True' when a virtual user failed. A database that can't take the
-- run row only costs the recording: the script still runs.
runForeground :: (IO () -> IO ()) -> ForegroundRun -> IO Bool
runForeground onStart fr = foregroundWith (const (pure ())) onStart fr vu finish
  where
    vu reporter capCtx newMgr cue _ hole =
        courier reporter capCtx newMgr (frInputs fr) (frScript fr) (cue, frDuration fr) hole
    finish results = pure (failed, status, Nothing)
      where
        failed = or [ b | Just b <- results ]
        status | failed                 = "failed"
               | any isNothing results  = "cancelled"
               | otherwise              = "completed"

-- | Run a @[Load]@ script like 'runForeground', and judge the run: each user
-- runs the script once, their starts spread evenly over the load's window. The
-- run is recorded as @completed@, @failed@ or @inconclusive@, or @cancelled@
-- when it was stopped and nothing was certain by then.
runLoad :: (IO () -> IO ()) -> ForegroundRun -> Load -> IO Verdict
runLoad = runLoadWith (const (pure ()))

-- | 'runLoad', telling the first argument the run's id, or why it can't be
-- recorded, before anything is sent.
runLoadWith :: (Either Text Int64 -> IO ()) -> (IO () -> IO ()) -> ForegroundRun -> Load -> IO Verdict
runLoadWith onRecorded onStart fr load = do
    began <- newEmptyMVar
    exchanges <- newTVarIO []
    let onStart' stop = getMonotonicTime >>= putMVar began >> onStart stop
        vu reporter capCtx newMgr cue i hole = do
            start <- readMVar began
            let intended = start + fromIntegral (staggerMicros (loadWithin load) (loadUsers load) i) / 1e6
            firstSend <- newTVarIO Nothing
            sleepUntil cue intended
            r <- courierWith
                (\ex -> atomically $ do
                    modifyTVar' firstSend (<|> Just (exLeftAt ex))
                    modifyTVar' exchanges (ex :))
                reporter capCtx newMgr (frInputs fr) (frScript fr) (cue, 0)
            sent <- readTVarIO firstSend
            putMVar hole (either endOf (const (maybe Unfinished (const Finished) sent)) r, (,) intended <$> sent)
        finish users = do
            seen <- readTVarIO exchanges
            start <- readMVar began
            let ends = [ maybe Unfinished fst u | u <- users ]
                verdict = judge load Results
                    { rsEnds = ends
                    , rsTimes = [ if exAnswered ex then Just (exMillis ex) else Nothing | ex <- seen ]
                    , rsHealth = summarizeSends lateAfterMs
                        [ (intended * 1000, left * 1000) | Just (_, Just (intended, left)) <- users ]
                    , rsPlanned = [ fromIntegral (staggerMicros (loadWithin load) (loadUsers load) i) / 1e6 | i <- [0 .. loadUsers load - 1] ]
                    , rsStarted = [ left - start | Just (_, Just (_, left)) <- users ]
                    , rsOpen = [ (exLeftAt ex, exLeftAt ex + exMillis ex / 1000) | ex <- seen ]
                    }
                recorded status = (verdict, status, Just (TE.decodeUtf8 (BL.toStrict (encode verdict))))
            pure $ recorded (case vdOutcome verdict of
                Passed -> "completed"
                Failed -> "failed"
                Inconclusive | Unfinished `elem` ends -> "cancelled"
                             | otherwise -> "inconclusive")
    foregroundWith onRecorded onStart' fr { frNvu = loadUsers load, frDuration = 0 } vu finish
  where
    endOf e
        | Just why <- localFault e = OurFault why
        | Just (AssertionFailure _) <- fromException e = WrongAnswer
        | otherwise = NoAnswer

    -- A stopped run doesn't wait for the users who haven't started.
    sleepUntil cue at = do
        now <- getMonotonicTime
        when (at > now) $ do
            due <- registerDelay (ceiling ((at - now) * 1e6))
            atomically $ do
                isDue <- readTVar due
                state <- readTVar cue
                check (isDue || state == Stopped)

-- | The parts 'runForeground' and 'runLoad' share. @vu@ is one virtual user,
-- given its number; it fills its hole when done. @finish@ gets what the users
-- left ('Nothing' for one still busy when a stopped run gave up on it), and
-- returns the result, and the status and verdict to record. @onRecorded@ is
-- told the run's id before any user starts.
foregroundWith
    :: (Either Text Int64 -> IO ()) -> (IO () -> IO ()) -> ForegroundRun
    -> (Reporter -> Maybe CaptureCtx -> IO Http.Manager -> TVar RunState -> Int -> MVar u -> IO ())
    -> ([Maybe u] -> IO (r, Text, Maybe Text))
    -> IO r
foregroundWith onRecorded onStart fr vu finish = do
    conn <- initDb
    sock <- controlSocketPath
    inserted <- insertRun conn (frSource fr) RunRow
        { runId = 0
        , runName = frName fr
        , runScriptPath = frScriptPath fr
        , runStartedAt = 0
        , runEndedAt = ETStillRunning
        , runStatus = "running"
        , runConcurrency = frNvu fr
        , runRateLimit = 0.0
        , runControlSocket = Text.pack sock
        }
    onRecorded inserted
    recording <- case inserted of
        Right rid -> do
            (capCtx, flushCapture) <- startCapture conn rid
            pure (Just (rid, capCtx, flushCapture))
        Left err -> do
            hPutStrLn stderr ("warning: this run will not be recorded: " ++ Text.unpack err)
            pure Nothing

    cue <- newTVarIO Running
    let stop = atomically (writeTVar cue Stopped)
    drawer <- replicateM (frNvu fr) newEmptyMVar
    newMgr <- Http.managerFactory (riTls (frInputs fr))
    reporter <- newReporterWith (riVerbose (frInputs fr))
    forM_ (zip [0 ..] drawer) $ \(workerId, hole) ->
        forkIO $ vu reporter (fmap (\(_, capCtx, _) -> capCtx workerId) recording) newMgr cue workerId hole
    onStart stop

    -- Control channel: pause/resume/stop from the dashboard or MCP.
    listening <- startControlListener sock $ \msg ->
        case parseControlSignal msg of
            Just SigPause  -> atomically $ writeTVar cue Paused
            Just SigResume -> atomically $ writeTVar cue Running
            Just SigStop   -> stop
            Nothing        -> hPutStrLn stderr ("hh200: ignoring control message: " ++ show msg)
    stopListening <- case listening of
        Right stopL -> pure stopL
        Left why -> do
            hPutStrLn stderr ("warning: control socket unavailable (" ++ Text.unpack why
                ++ "); pause/resume/stop will not reach this run")
            pure (pure ())

    -- The run ends when every VU is done, or on its timer (timed runs only).
    _ <- forkIO $ mapM_ readMVar drawer >> stop
    when (frDuration fr > 0) $
        void $ forkIO $ threadDelay (frDuration fr * 1000000) >> stop

    atomically $ check . (== Stopped) =<< readTVar cue
    stopListening

    -- A stopped VU finishes its current iteration; wait briefly for that so
    -- its requests and verdict are recorded, but don't hang on a slow server.
    _ <- timeout stopGraceMicros (mapM_ readMVar drawer)
    results <- mapM tryReadMVar drawer
    (result, status, verdict) <- finish results
    forM_ recording $ \(rid, _, flushCapture) -> do
        flushCapture
        -- First, so that a finished run always has its verdict.
        mapM_ (saveVerdict conn rid) verdict
        finished <- finishRun conn rid status
        either (\e -> hPutStrLn stderr ("warning: could not record the run's end: " ++ Text.unpack e))
               pure finished
    closeDb conn
    pure result

-- | 'runOnce', recording nothing: no @runs@ row, no captured requests, and
-- the database isn't opened.
fetchBody :: RunInputs -> Script -> IO (Maybe BL.ByteString)
fetchBody = runOnce Nothing

-- | Run a script once, as one virtual user, and return the last response's
-- body: what @hh200 --call@ prints and @hh200 -o PATH@ writes. The body is
-- read whole before this returns, so a connection that drops early is a
-- failure, never a partial body. There is no control socket: one pass over a
-- script has nothing to pause.
--
-- With a name, script path and source, the run is recorded with them. A database that
-- can't take it only costs the recording.
--
-- 'Nothing' when the script has no requests, or a request failed (no
-- response, a failed check, bad input); the reason is already on stderr.
runOnce :: Maybe (Text, Text, Text) -> RunInputs -> Script -> IO (Maybe BL.ByteString)
runOnce _ _ script | null (callItems script) = do
    hPutStrLn stderr "error: the script sends no requests, so there is no body to write"
    pure Nothing
runOnce record inputs script = case record of
    Nothing -> once Nothing
    Just (name, path, source) -> do
        conn <- initDb
        inserted <- insertRun conn source RunRow
            { runId = 0
            , runName = name
            , runScriptPath = path
            , runStartedAt = 0
            , runEndedAt = ETStillRunning
            , runStatus = "running"
            , runConcurrency = 1
            , runRateLimit = 0.0
            , runControlSocket = ""
            }
        body <- case inserted of
            Left err -> do
                hPutStrLn stderr ("warning: this run will not be recorded: " ++ Text.unpack err)
                once Nothing
            Right rid -> do
                (capCtx, flushCapture) <- startCapture conn rid
                body <- once (Just (capCtx 0))
                flushCapture
                finished <- finishRun conn rid (maybe "failed" (const "completed") body)
                either (\e -> hPutStrLn stderr ("warning: could not record the run's end: " ++ Text.unpack e))
                       pure finished
                pure body
        closeDb conn
        pure body
  where
    once capCtx = do
        r <- try $ do
            mgr <- Http.newManager (riTls inputs)
            reporter <- newReporterWith (riVerbose inputs)
            let ctx = CourierCtx { courierName = Nothing, courierCapture = capCtx
                                 , courierFiles = riFiles inputs, courierManager = mgr
                                 , courierReporter = reporter
                                 , courierObserve = const (pure ()) }
            final <- runScriptFinalEnv ctx script (seedEnv inputs)
            pure (HC.responseBody (BEL.storedResponse final))
        case r of
            Right body -> pure (Just body)
            Left (e :: SomeException) -> do
                when (not (wasReported e)) $
                    hPutStrLn stderr ("error: " ++ Text.unpack (plainException e))
                pure Nothing

-- | How long a stopped foreground run waits for in-flight iterations.
stopGraceMicros :: Int
stopGraceMicros = 2000000

-- | Drains the capture queue into SQLite on a single thread (a @Connection@ is
-- not safe to share across threads). Whatever has queued up is written in one
-- transaction, so a fast run doesn't pay a commit per insert and falls behind.
-- Terminates on the @Nothing@ sentinel, once everything before it is written.
runWriter :: Connection -> TQueue (Maybe CapturedRequest) -> MVar () -> IO ()
runWriter conn queue done = loop
  where
    loop = do
        batch <- atomically $ (:) <$> readTQueue queue <*> flushTQueue queue
        let evs = [ ev | Just ev <- takeWhile isJust batch ]
            sentinel = any isNothing batch
        when (not (null evs)) $ do
            written <- try (withTransaction conn (mapM_ (insertCapturedRequest conn) evs))
            case written of
                Left (e :: SomeException) ->
                    hPutStrLn stderr ("warning: " ++ show (length evs)
                        ++ " captured requests were not recorded: " ++ displayException e)
                Right () -> pure ()
        if sentinel then putMVar done () else loop

-- | 'startRun', recording who asked for the run.
--
-- Stub: not implemented. Pinned by @InterplaySpec@.
startRunFrom :: RunOrigin -> RunRequest -> IO (Either StartError Int64)
startRunFrom = undefined

-- | Stop a run on behalf of its owner. 'Left', leaving the run alone, when
-- somebody else started it.
--
-- Stub: not implemented. Pinned by @InterplaySpec@.
stopRunFrom :: RunOrigin -> Int64 -> IO (Either Text ())
stopRunFrom = undefined
