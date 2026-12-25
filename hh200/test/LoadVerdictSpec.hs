{-# LANGUAGE OverloadedStrings #-}

-- | A script with @[Load]@ ends with a verdict: passed, failed, or
-- inconclusive when hh200's own side of the run went wrong, so that nothing is
-- blamed on the target, or credited to it, by mistake.
module LoadVerdictSpec (spec) where

import           Control.Concurrent (forkIO, threadDelay)
import           Control.Concurrent.STM (atomically, modifyTVar', newTVarIO, readTVarIO)
import           Control.Exception (try)
import           Control.Monad (void)
import           Data.List (isInfixOf)
import           Data.Text (Text)
import qualified Data.Text as T
import           GHC.Clock (getMonotonicTime)
import           Network.HTTP.Types.Status (status500)
import           Network.Wai.Handler.Warp (testWithApplication)
import           System.Exit (ExitCode (..))
import           Test.Tasty
import           Test.Tasty.HUnit
import qualified Web.Scotty as S

import           Hh200.Cli (Args (..), go, mkArgs)
import           Hh200.Control (controlSocketWriter)
import           Hh200.Database
import           Hh200.Inputs (defaultRunInputs)
import           Hh200.Runner (ForegroundRun (..), RunRequest (..), StartError (..), runLoad, startRun)
import           Hh200.Scanner (replaceStr)
import           Hh200.Types (Bound (..), Limit (..), Load (..), Script (..), Spec (..))
import           Hh200.Verdict
import           Support.Env (withScript, withSocketPath, withTestDb)
import           Support.Runs (awaitSocket)
import           Support.Script (compiledAt, refusedPort)

spec :: TestTree
spec = testGroup "Load verdicts"
    [ testCase "every user runs the script once, spread over the window, and the run passes" $
        withTarget $ \port arrivals _ -> do
            (v, status) <- run port "[Load]\nusers: 5\nwithin: 400ms\n[Specs]\np95 <= 5s\n\nGET http://127.0.0.1:PORT/ok\n"
            (vdOutcome v, status) @?= (Passed, "completed")
            headline v @?= "passed: 5 users within 400ms"
            assertReports v ["failed == 0      0 of 5 users failed", "p95 <= 5s        ", "over 5 requests", "started on time"]
            times <- arrivals
            length times @?= 5
            let spread = maximum times - minimum times
            assertBool ("spread over " ++ show spread ++ " s") (spread > 0.3 && spread < 1.5)

    , testCase "without 'within', everyone starts at once" $
        withTarget $ \port arrivals _ -> do
            (v, _) <- run port "[Load]\nusers: 20\n\"a name\"\nGET http://127.0.0.1:PORT/ok\n"
            headline v @?= "passed: 20 users at the same instant"
            length <$> arrivals >>= (@?= 20)

    , testCase "a wrong answer fails the run, though no spec says so" $
        withTarget $ \port _ _ -> do
            (v, status) <- run port "[Load]\nusers: 2\n[Specs]\np95 <= 5s\nGET http://127.0.0.1:PORT/broken\n"
            (vdOutcome v, status) @?= (Failed, "failed")
            headline v @?= "failed: failed == 0"
            assertReports v ["2 of 2 users failed"]

    , testCase "as many failures as the script allows still pass" $
        withTarget $ \port _ _ -> do
            (v, _) <- run port "[Load]\nusers: 2\n[Specs]\nfailed <= 100%\nGET http://127.0.0.1:PORT/broken\n"
            vdOutcome v @?= Passed

    , testCase "a slow target fails a percentile" $
        withTarget $ \port _ _ -> do
            (v, _) <- run port "[Load]\nusers: 2\n[Specs]\np95 <= 50ms\nGET http://127.0.0.1:PORT/slow\n"
            headline v @?= "failed: p95 <= 50ms"

    , testCase "a target that doesn't answer fails the run, and is never fast" $ do
        port <- refusedPort
        (v, _) <- isolated (run port "[Load]\nusers: 2\n[Specs]\np50 <= 1m\nGET http://127.0.0.1:PORT/\n")
        headline v @?= "failed: failed == 0, p50 <= 1m"
        assertReports v ["no response, over 2 requests"]

    , testCase "users who start late make a pass inconclusive" $
        withTarget $ \port _ sock -> do
            pauseFor sock 500000
            (v, status) <- run port "[Load]\nusers: 11\nwithin: 1s\nGET http://127.0.0.1:PORT/ok\n"
            (vdOutcome v, status) @?= (Inconclusive, "inconclusive")
            assertBool (T.unpack (headline v)) ("is too late to blame the target" `T.isSuffixOf` headline v)

    , testCase "a wrong answer is the target's fault even then" $
        withTarget $ \port _ sock -> do
            pauseFor sock 500000
            (v, _) <- run port "[Load]\nusers: 11\nwithin: 1s\n[Specs]\np95 <= 1ms\nGET http://127.0.0.1:PORT/broken\n"
            headline v @?= "failed: failed == 0"

    , testCase "a stopped run is inconclusive, and doesn't wait for users yet to start" $
        withTarget $ \port arrivals _ -> do
            t0 <- getMonotonicTime
            (v, status) <- runStopping (Just 300000) port "[Load]\nusers: 3\nwithin: 60s\nGET http://127.0.0.1:PORT/ok\n"
            t1 <- getMonotonicTime
            (vdOutcome v, status) @?= (Inconclusive, "cancelled")
            headline v @?= "inconclusive: stopped with 2 users unfinished"
            length <$> arrivals >>= (@?= 1)
            assertBool ("took " ++ show (t1 - t0) ++ " s") (t1 - t0 < 1.5)

    , testCase "a request that can't be made is inconclusive" $
        withTarget $ \port _ _ -> do
            (v, _) <- run port "[Load]\nusers: 2\nGET http://127.0.0.1:PORT/{{NOPE}}\n"
            assertBool (T.unpack (headline v)) ("inconclusive: 2 users couldn't send: unbound variable {{NOPE}}" `T.isPrefixOf` headline v)

    , testCase "the exit status is 0, 1 or 3; 2 when flags contradict [Load]" $
        withTarget $ \port arrivals _ -> do
            let exits args src = withScript (replaceStr "PORT" (show port) src) $ \path ->
                    either id (const ExitSuccess) <$> try (go args { source = Just path })
                script path = "[Load]\nusers: 2\nGET http://127.0.0.1:PORT/" ++ path ++ "\n"
            exits mkArgs (script "ok") >>= (@?= ExitSuccess)
            exits mkArgs (script "broken") >>= (@?= ExitFailure 1)
            exits mkArgs (script "{{NOPE}}") >>= (@?= ExitFailure 3)
            before <- length <$> arrivals
            exits mkArgs { nvu = 3 } (script "ok") >>= (@?= ExitFailure 2)
            exits mkArgs { duration = 1 } (script "ok") >>= (@?= ExitFailure 2)
            exits mkArgs { output = Just "-" } (script "ok") >>= (@?= ExitFailure 2)
            length <$> arrivals >>= (@?= before)

    , testCase "the dashboard refuses another load than the script's, as the command line does" $
        withTarget $ \_ _ _ -> withScript "[Load]\nusers: 2\nGET http://127.0.0.1:1/\n" $ \path -> do
            r <- startRun RunRequest { reqName = "", reqScript = T.pack path, reqNvu = 5, reqDuration = 0, reqRampUp = 0 }
            case r of
                Left (StartRejected why) -> assertBool (T.unpack why) ("[Load] says how" `T.isPrefixOf` why)
                other -> assertFailure (show other)

      -- Not reachable from outside: a machine out of files, and exact ranks.
    , testCase "slowness and missing answers prove nothing when this machine ran out of files" $ do
        let v = judge (load 3 [noFailures, PercentileSpec "p50 <= 1ms" 50 AtMost 1000])
                (results [Finished, NoAnswer, OurFault "too many open files"] [Just 900, Nothing, Nothing])
        headline v @?= "inconclusive: 1 user couldn't send: too many open files"
    , testCase "a percentile is the nearest rank, and '<' excludes the limit" $ do
        let times = map (Just . fromIntegral) [100, 99 .. 1 :: Int]
            outcome s = vdOutcome (judge (load 100 [s]) (results (replicate 100 Finished) times))
        outcome (PercentileSpec "" 95 AtMost 95000) @?= Passed
        outcome (PercentileSpec "" 95 Below 95000) @?= Failed
        outcome (PercentileSpec "" 95 AtMost 94000) @?= Failed
        outcome (PercentileSpec "" 1 AtMost 1000) @?= Passed
    , testCase "the most requests open at once, and who had started when, are counted" $ do
        let v = judge (load 2 []) (results [Finished, Finished] [])
                { rsPlanned = [0, 1], rsStarted = [0, 4], rsOpen = [(0, 2), (1, 3), (1.5, 2), (2, 5), (3, 4)] }
        vdOpenAtOnce v @?= 3
        [ row | row@(t, _, _) <- vdStarts v, t `elem` [0, 1, 4] ] @?= [(0, 1, 1), (1, 2, 1), (4, 2, 2)]
    , testCase "a percentage is of the users asked for" $ do
        let outcome n = vdOutcome (judge (load 200 [FailedSpec "" AtMost (PercentOfUsers 1)])
                (results (replicate n WrongAnswer ++ replicate (200 - n) Finished) []))
        map outcome [2, 3] @?= [Passed, Failed]
    ]
  where
    load n specs = Load { loadUsers = n, loadWithin = 0, loadSpecs = specs, loadAgreed = [] }
    noFailures = FailedSpec "failed == 0" AtMost (Users 0)
    results ends times = Results { rsEnds = ends, rsTimes = times, rsHealth = RunHealth (length ends) 0 False
                                    , rsPlanned = [], rsStarted = [], rsOpen = [] }

headline :: Verdict -> Text
headline = T.takeWhile (/= '\n') . vdReport

assertReports :: Verdict -> [String] -> Assertion
assertReports v = mapM_ (\s -> assertBool (s ++ "\nnot in\n" ++ report) (s `isInfixOf` report))
  where report = T.unpack (vdReport v)

-- | Pause the run about to start, then resume it this many microseconds later.
pauseFor :: FilePath -> Int -> IO ()
pauseFor sock micros = void $ forkIO $ do
    awaitSocket sock
    controlSocketWriter sock "pause"
    threadDelay micros
    controlSocketWriter sock "resume"

-- | The verdict on a script (PORT replaced), and the status its run is recorded with.
run :: Int -> String -> IO (Verdict, Text)
run = runStopping Nothing

runStopping :: Maybe Int -> Int -> String -> IO (Verdict, Text)
runStopping stopAfter port src = do
    script <- compiledAt port src
    asked <- maybe (assertFailure "no [Load]") pure (scriptLoad script)
    let onStart stop = mapM_ (\micros -> void (forkIO (threadDelay micros >> stop))) stopAfter
    v <- runLoad onStart ForegroundRun
        { frName = "load.hhs", frScriptPath = "/scripts/load.hhs", frSource = T.pack src, frInputs = defaultRunInputs
        , frScript = script, frNvu = 1, frDuration = 0 } asked
    conn <- initDb
    runs <- listRuns conn
    closeDb conn
    case runs of
        [r] | runConcurrency r == loadUsers asked -> pure (v, runStatus r)
        _ -> assertFailure ("expected one run of " ++ show (loadUsers asked) ++ " users, got " ++ show (length runs))

isolated :: IO a -> IO a
isolated act = withTestDb False (withSocketPath (const act))

-- | A server, when each request reached it, and the run's control socket.
withTarget :: (Int -> IO [Double] -> FilePath -> IO a) -> IO a
withTarget act = withTestDb False $ withSocketPath $ \sock -> do
    seen <- newTVarIO []
    let arrived = S.liftIO $ getMonotonicTime >>= \t -> atomically (modifyTVar' seen (t :))
        app = do
            S.get "/ok" $ arrived >> S.text "fine"
            S.get "/slow" $ arrived >> S.liftIO (threadDelay 200000) >> S.text "late"
            S.get "/broken" $ arrived >> S.status status500 >> S.text "broken"
    testWithApplication (S.scottyApp app) $ \port -> act port (readTVarIO seen) sock
