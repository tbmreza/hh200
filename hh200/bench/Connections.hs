{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | How many connections one @hh200@ process holds, and what each costs.
--
-- For each N, starts a local warp server, runs the real @hh200@ binary against
-- it (@--nvu N --duration D@, one GET per iteration, captured to SQLite like
-- any CLI run), and measures the client from outside:
--
-- * time until the server sees N connections open at once;
-- * requests/s once they are (over the whole run if they never are);
-- * peak RSS (@VmHWM@ in @/proc@) and the RTS's peak live heap, total and per
--   VU above the N = 1 run (left out if the N connections were never all open:
--   it would average in VUs that hold none).
--
-- The server runs in this process, so its memory isn't counted. Each N gets
-- a fresh server port: connections the last run left in TIME_WAIT hold ports
-- for that port only.
--
-- Run: @stack bench --ba "--hh200 $(stack path --local-install-root)/bin/hh200"@
-- Linux and WSL2 only for now (@/proc@, @RLIMIT_NOFILE@); see ROADMAP.md.
module Main (main) where

import           Control.Concurrent (forkIO, killThread, threadDelay)
import           Control.Exception (SomeException, bracket, evaluate, try)
import           Control.Monad (forM, forM_, unless, when)
import qualified Data.ByteString.Char8 as BS
import           Data.IORef
import           Data.List (isInfixOf, nub, sortOn)
import           Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import           Data.Time.Clock (UTCTime, diffUTCTime, getCurrentTime)
import           GHC.Conc (getNumProcessors)
import           Network.HTTP.Types (status200)
import qualified Network.Socket as N
import qualified Network.Wai as Wai
import qualified Network.Wai.Handler.Warp as Warp
import           Options.Applicative
import           System.Directory (createDirectoryIfMissing, doesFileExist, findExecutable, removePathForcibly)
import           System.Environment (getEnvironment)
import           System.Exit (ExitCode (..), exitFailure)
import           System.FilePath ((</>))
import           System.IO
import           System.IO.Temp (withSystemTempDirectory)
import           System.Posix.Resource
import           System.Process
import           Text.Printf (printf)
import           Text.Read (readMaybe)

data Opts = Opts
    { optBin      :: FilePath
    , optNvus     :: [Int]
    , optDuration :: Int
    , optKeep     :: Maybe FilePath
    }

opts :: ParserInfo Opts
opts = info (helper <*> parser) (fullDesc <> progDesc "Benchmark concurrent connections per hh200 process")
  where
    parser = Opts
        <$> strOption (long "hh200" <> metavar "PATH" <> help "The hh200 binary to measure")
        <*> option (eitherReader nvuList) (long "nvu" <> metavar "N,N,..." <> value [1, 1000, 4000, 10000]
                <> showDefaultWith (const "1,1000,4000,10000")
                <> help "Virtual users per run. Include 1 to get per-VU costs.")
        <*> option (eitherReader positive) (long "duration" <> metavar "SECS" <> value 20 <> showDefault
                <> help "Length of each run")
        <*> optional (strOption (long "keep" <> metavar "DIR"
                <> help "Keep each run's script, stdout, stderr, RTS stats and database in DIR, replacing an earlier benchmark's"))
    nvuList s = maybe (Left "expected a comma-separated list of positive numbers") Right
        (mapM positiveInt (splitOn ',' s))
    positive = maybe (Left "expected a positive whole number") Right . positiveInt
    positiveInt w = readMaybe w >>= \n -> if n > 0 then Just n else Nothing

splitOn :: Char -> String -> [String]
splitOn c s = case break (== c) s of
    (w, [])       -> [w]
    (w, _ : rest) -> w : splitOn c rest

main :: IO ()
main = do
    o <- execParser opts
    bin <- resolveBin (optBin o)
    hSetBuffering stdout LineBuffering
    raiseFdLimit
    printEnvironment
    let nvus = sortOn id (nub (optNvus o))
    let inDir act = maybe (withSystemTempDirectory "hh200-bench" act)
                          (\d -> createDirectoryIfMissing True d >> act d) (optKeep o)
    results <- inDir $ \dir ->
        forM nvus $ \n -> do
            hPutStrLn stderr (printf "nvu = %d ..." n)
            runOne bin dir (optDuration o) n
    printResults results

resolveBin :: FilePath -> IO FilePath
resolveBin path = do
    exists <- doesFileExist path
    found <- if exists then pure (Just path) else findExecutable path
    case found of
        Just p -> pure p
        Nothing -> hPutStrLn stderr ("error: no hh200 binary at " ++ path) >> exitFailure

-- | The server needs a descriptor per connection. hh200 inherits the raised
-- limit, so its own startup limit (item 4 in the roadmap) isn't what's tested.
raiseFdLimit :: IO ()
raiseFdLimit = do
    lims <- getResourceLimit ResourceOpenFiles
    setResourceLimit ResourceOpenFiles lims { softLimit = hardLimit lims }

-- * The machine

printEnvironment :: IO ()
printEnvironment = do
    version <- readProcText "/proc/version"
    ports <- readProcText "/proc/sys/net/ipv4/ip_local_port_range"
    somaxconn <- readProcText "/proc/sys/net/core/somaxconn"
    meminfo <- readProcText "/proc/meminfo"
    cores <- getNumProcessors
    fds <- getResourceLimit ResourceOpenFiles
    let platform | "microsoft" `isInfixOf` map toLowerAscii version = "WSL2"
                 | otherwise = "Linux" :: String
        memTotal = listToMaybe [ w | l <- lines meminfo, ("MemTotal:" : w : _) <- [words l] ]
    putStrLn "## Machine\n"
    printf "- platform: %s, %d cores, MemTotal %s kB\n" platform cores (fromMaybe "?" memTotal)
    printf "- ephemeral ports: %s (%s per destination)\n" (unwords (words ports)) (portBudget ports)
    printf "- somaxconn: %s, open files (soft, after raising): %s\n" (trim somaxconn) (showLimit (softLimit fds))
    putStrLn ""
  where
    showLimit (ResourceLimit l) = show l
    showLimit ResourceLimitInfinity = "unlimited"
    showLimit ResourceLimitUnknown = "unknown"

portBudget :: String -> String
portBudget s = case mapMaybe readMaybe (words s) :: [Int] of
    [lo, hi] -> show (hi - lo + 1)
    _ -> "?"

readProcText :: FilePath -> IO String
readProcText p = either (\(_ :: SomeException) -> "") BS.unpack <$> try (BS.readFile p)

toLowerAscii :: Char -> Char
toLowerAscii c = if c >= 'A' && c <= 'Z' then toEnum (fromEnum c + 32) else c

trim :: String -> String
trim = unwords . words

-- * The server

data Server = Server
    { srvPort     :: Int
    , srvOpen     :: IORef Int
    , srvPeakOpen :: IORef Int
    , srvRequests :: IORef Int
    }

-- | A warp server on a fresh loopback port that counts open connections and
-- requests.
withServer :: (Server -> IO a) -> IO a
withServer act = do
    open <- newIORef 0
    peak <- newIORef 0
    reqs <- newIORef 0
    bracket listenSocket N.close $ \sock -> do
        port <- fromIntegral <$> N.socketPort sock
        let onOpen _ = do
                n <- atomicModifyIORef' open (\x -> (x + 1, x + 1))
                atomicModifyIORef' peak (\p -> (max p n, ()))
                pure True
            onClose _ = atomicModifyIORef' open (\x -> (x - 1, ()))
            app _ respond = do
                atomicModifyIORef' reqs (\x -> (x + 1, ()))
                respond (Wai.responseLBS status200 [("Content-Type", "text/plain")] "ok")
            settings = Warp.setOnOpen onOpen
                     $ Warp.setOnClose onClose
                     $ Warp.setTimeout 600
                     $ Warp.setPort port Warp.defaultSettings
        bracket (forkIO (Warp.runSettingsSocket settings sock app)) killThread $ \_ ->
            act Server { srvPort = port, srvOpen = open, srvPeakOpen = peak, srvRequests = reqs }
  where
    listenSocket = do
        sock <- N.socket N.AF_INET N.Stream N.defaultProtocol
        N.setSocketOption sock N.ReuseAddr 1
        N.bind sock (N.SockAddrInet 0 (N.tupleToHostAddress (127, 0, 0, 1)))
        -- The kernel caps this at somaxconn. A full SYN queue delays
        -- connections by the client's retransmit (1 s, then 3 s), which would
        -- show up as hh200's connect time.
        N.listen sock 65535
        pure sock

-- * One run

data Result = Result
    { rNvu          :: Int
    , rConnectedIn  :: Maybe Double   -- ^ seconds from launch to N open at once
    , rPeakOpen     :: Int
    , rRequests     :: Int
    , rRps          :: Double
    , rPeakRssKb    :: Maybe Int
    , rMaxLiveBytes :: Maybe Integer
    , rGcShare      :: Maybe Double   -- ^ GC's share of the process's CPU time
    , rCoresBusy    :: Maybe Double   -- ^ CPU seconds per wall-clock second
    , rExit         :: ExitCode
    , rStderr       :: [String]
    }

runOne :: FilePath -> FilePath -> Int -> Int -> IO Result
runOne bin dir duration n = withServer $ \srv -> do
    let file name = dir </> (name ++ "-" ++ show n)
        script = file "script" ++ ".hhs"
        rtsStats = file "rts"
        outFile = file "out"
        errFile = file "err"
        dbFile = file "run" ++ ".db"
    -- With --keep, an earlier benchmark may have left its database here.
    forM_ ["", "-wal", "-shm"] $ \suffix -> removePathForcibly (dbFile ++ suffix)
    writeFile script ("GET http://127.0.0.1:" ++ show (srvPort srv) ++ "/\nHTTP 200\n")
    environment <- getEnvironment
    let ours = [("HH200_SQLITE", dbFile), ("HH200_CONTROL_SOCKET", file "ctl" ++ ".sock")]
        env' = ours ++ filter ((`notElem` map fst ours) . fst) environment
        args = [ script, "--nvu", show n, "--duration", show duration
               , "+RTS", "-t" ++ rtsStats, "--machine-readable", "-RTS" ]
    (exit, sample) <-
        withFile outFile WriteMode $ \outH ->
        withFile errFile WriteMode $ \errH -> do
            started <- getCurrentTime
            (_, _, _, ph) <- createProcess (proc bin args)
                { env = Just env', std_in = NoStream, std_out = UseHandle outH, std_err = UseHandle errH }
            pid <- getPid ph
            watch srv ph pid started (fromIntegral duration) n
    errLines <- lines <$> readFile errFile
    _ <- evaluate (length errLines)
    stats <- rtsStatsFile rtsStats
    let stat k = lookup k stats >>= readMaybe
        gcShare = do
            gc <- stat "GC_cpu_seconds"
            mut <- stat "mut_cpu_seconds"
            if gc + mut > 0 then Just (gc / (gc + mut)) else Nothing
    peakOpen <- readIORef (srvPeakOpen srv)
    pure Result
        { rNvu = n
        , rConnectedIn = smConnectedIn sample
        , rPeakOpen = peakOpen
        , rRequests = smRequests sample
        , rRps = smRps sample
        , rPeakRssKb = smPeakRssKb sample
        , rMaxLiveBytes = stat "max_bytes_used"
        , rGcShare = gcShare
        , rCoresBusy = do
            cpu <- stat "total_cpu_seconds"
            wall <- stat "total_wall_seconds"
            if wall > 0 then Just (cpu / wall) else Nothing
        , rExit = exit
        , rStderr = errLines
        }

data Sample = Sample
    { smConnectedIn :: Maybe Double
    , smRequests    :: Int
    , smRps         :: Double
    , smPeakRssKb   :: Maybe Int
    }

-- | Poll the server's counters and the process's memory until it exits.
-- Requests/s is counted from the moment all N are connected (or from launch)
-- to the end of the run's duration, so start-up and shutdown don't dilute it.
watch :: Server -> ProcessHandle -> Maybe Pid -> UTCTime -> Double -> Int -> IO (ExitCode, Sample)
watch srv ph mPid startedAt duration n = loop Nothing Nothing Nothing
  where
    loop connected endMark peakRss = do
        now <- getCurrentTime
        open <- readIORef (srvOpen srv)
        reqs <- readIORef (srvRequests srv)
        rss <- maybe (pure Nothing) peakRssKb mPid
        let peakRss' = maxMaybe peakRss rss
            connected' = case connected of
                Nothing | open >= n -> Just (now, reqs)
                _ -> connected
            endMark' = case endMark of
                Nothing | elapsed now >= duration -> Just (now, reqs)
                _ -> endMark
        exited <- getProcessExitCode ph
        case exited of
            Just code -> do
                total <- readIORef (srvRequests srv)
                let end = fromMaybe (now, total) endMark'
                    (from, fromReqs) = fromMaybe (startedAt, 0) connected'
                    window = realToFrac (diffUTCTime (fst end) from) :: Double
                    rps = if window > 0 then fromIntegral (snd end - fromReqs) / window else 0
                pure (code, Sample
                    { smConnectedIn = fmap (elapsed . fst) connected'
                    , smRequests = total
                    , smRps = rps
                    , smPeakRssKb = peakRss'
                    })
            Nothing -> do
                -- Give a stuck run a minute past its duration, then stop it.
                when (elapsed now > duration + 60) $ terminateProcess ph
                threadDelay 50_000
                loop connected' endMark' peakRss'
    elapsed t = realToFrac (diffUTCTime t startedAt) :: Double

maxMaybe :: Ord a => Maybe a -> Maybe a -> Maybe a
maxMaybe (Just a) (Just b) = Just (max a b)
maxMaybe a Nothing = a
maxMaybe Nothing b = b

-- | The process's peak resident set so far (@VmHWM@), in kB.
peakRssKb :: Pid -> IO (Maybe Int)
peakRssKb pid = do
    status <- readProcText ("/proc/" ++ show pid ++ "/status")
    pure (listToMaybe [ k | l <- lines status, ("VmHWM:" : v : _) <- [words l], Just k <- [readMaybe v] ])

-- | The RTS's statistics, from @+RTS -t --machine-readable@. @max_bytes_used@
-- (peak live heap) is sampled at major collections only, so it can miss a
-- short peak.
rtsStatsFile :: FilePath -> IO [(String, String)]
rtsStatsFile path = do
    text <- either (\(_ :: SomeException) -> "") id <$> try (readFile path >>= \s -> evaluate (length s) >> pure s)
    -- The first line is the command line; the rest is a Haskell list.
    pure (fromMaybe [] (readMaybe (unlines (drop 1 (lines text)))))

-- * Report

printResults :: [Result] -> IO ()
printResults results = do
    let base = listToMaybe [ r | r <- results, rNvu r == 1 ]
        perVu f r = do
            b <- base
            v <- f r
            bv <- f b
            _ <- rConnectedIn r
            if rNvu r > 1 then Just (fromIntegral (v - bv) / fromIntegral (rNvu r - 1) :: Double) else Nothing
    putStrLn "## Results\n"
    putStrLn "| VUs | all connected after | peak open | requests | req/s | peak RSS | RSS per VU | peak live heap | heap per VU | cores busy | GC share of CPU | exit |"
    putStrLn "|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---|"
    forM_ results $ \r ->
        printf "| %d | %s | %d | %d | %.0f | %s | %s | %s | %s | %s | %s | %s |\n"
            (rNvu r)
            (maybe "never" (printf "%.2f s") (rConnectedIn r) :: String)
            (rPeakOpen r)
            (rRequests r)
            (rRps r)
            (maybe "?" (showBytes . (* 1024) . toInteger) (rPeakRssKb r))
            (maybe "" (showBytes . round) (perVu (fmap (* 1024) . fmap toInteger . rPeakRssKb) r))
            (maybe "?" showBytes (rMaxLiveBytes r))
            (maybe "" (showBytes . round) (perVu rMaxLiveBytes r))
            (maybe "?" (printf "%.1f") (rCoresBusy r) :: String)
            (maybe "?" (\g -> printf "%.0f%%" (g * 100)) (rGcShare r) :: String)
            (showExit (rExit r))
    let noisy = [ r | r <- results, not (null (rStderr r)) ]
    unless (null noisy) $ do
        putStrLn "\n## hh200's stderr (distinct lines, first 5 per run)\n"
        forM_ noisy $ \r -> do
            printf "- %d VUs, %d lines:\n" (rNvu r) (length (rStderr r))
            forM_ (take 5 (nub (rStderr r))) $ \l -> putStrLn ("  - `" ++ take 200 l ++ "`")
  where
    showExit ExitSuccess = "0"
    showExit (ExitFailure c) = show c

showBytes :: Integer -> String
showBytes b
    | b >= 1024 * 1024 * 1024 = printf "%.2f GB" (fromIntegral b / (1024 * 1024 * 1024) :: Double)
    | b >= 1024 * 1024 = printf "%.1f MB" (fromIntegral b / (1024 * 1024) :: Double)
    | b >= 1024 = printf "%.1f KB" (fromIntegral b / 1024 :: Double)
    | otherwise = show b ++ " B"
