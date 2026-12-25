{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | A live run to watch and control: its target, its script, its socket and
-- its row in the database.
module Support.Runs
  ( withCountingServer
  , loopScript
  , slowLoopScript
  , eventually
  , startCliRun
  , awaitSocket
  , knownStatus
  , runStatus
  ) where

import           Control.Concurrent (forkIO, threadDelay)
import           Control.Concurrent.MVar (MVar, newEmptyMVar, putMVar, tryPutMVar, tryTakeMVar)
import           Control.Concurrent.STM (atomically, modifyTVar', newTVarIO, readTVarIO)
import           Control.Exception (SomeException, bracket, try)
import           Control.Monad (unless)
import           Data.Int (Int64)
import           Data.Text (Text)
import qualified Database.SQLite.Simple as Sqlite
import           Network.Wai.Handler.Warp (testWithApplication)
import           System.Environment (lookupEnv)
import           Test.Tasty.HUnit (assertFailure)
import qualified Web.Scotty as S

import           Hh200.Cli (Args (duration, source), go, mkArgs)
import           Hh200.Control (controlSocketWriter)
import qualified Hh200.Database as Db

-- | A server that counts the requests it gets, on an ephemeral port.
withCountingServer :: (IO Int -> Int -> IO a) -> IO a
withCountingServer act = do
    hits <- newTVarIO (0 :: Int)
    app <- S.scottyApp $ do
        S.get "/ok" $ do
            S.liftIO (atomically (modifyTVar' hits (+ 1)))
            S.text "ok"
        -- Not counted: for a run that should keep going without piling up
        -- captures (its writer flushes them all before the run completes).
        S.get "/slow" $ do
            S.liftIO (threadDelay 100000)
            S.text "ok"
    testWithApplication (pure app) (act (readTVarIO hits))

loopScript :: Int -> String
loopScript port = "GET http://127.0.0.1:" ++ show port ++ "/ok\nHTTP 200\n"

-- | Like 'loopScript', but about 10 requests a second.
slowLoopScript :: Int -> String
slowLoopScript port = "GET http://127.0.0.1:" ++ show port ++ "/slow\nHTTP 200\n"

-- | Wait until @p@ holds, checking every 50 ms, for up to @secs@ seconds.
eventually :: Int -> IO Bool -> IO Bool
eventually secs p = poll (secs * 20)
  where
    poll 0 = p
    poll n = do
        ok <- p
        if ok then pure True else threadDelay 50000 >> poll (n - 1 :: Int)

-- | Start a 30 s CLI load run in a thread; return a var filled when 'go' ends.
startCliRun :: FilePath -> IO (MVar (Either SomeException ()))
startCliRun script = do
    finished <- newEmptyMVar
    _ <- forkIO $ try (go mkArgs { source = Just script, duration = 30 }) >>= putMVar finished
    pure finished

-- | Wait for the run's listener to accept connections. The socket file alone
-- isn't enough: it appears at bind, just before the run listens. An empty
-- message is ignored by the run.
awaitSocket :: FilePath -> IO ()
awaitSocket sock = do
    up <- eventually 5 (either (\(_ :: SomeException) -> False) (const True) <$> try (controlSocketWriter sock ""))
    unless up $ assertFailure ("run never bound " ++ sock)

-- | 'runStatus', retried for up to @secs@ seconds until the database answers
-- (it reads 'Nothing' while the run's writer holds the lock). 'Nothing' only
-- if it never did.
knownStatus :: Int -> Int64 -> IO (Maybe Text)
knownStatus secs rid = do
    seen <- newEmptyMVar
    _ <- eventually secs $ do
        s <- runStatus rid
        maybe (pure False) (\v -> True <$ tryPutMVar seen v) s
    tryTakeMVar seen

-- | A run's status column, read straight from the test database. The run's
-- writer thread may hold the lock, so wait on it and treat a still-busy
-- database as "not known yet" ('eventually' retries).
runStatus :: Int64 -> IO (Maybe Text)
runStatus rid = do
    r <- try $ bracket openDb Sqlite.close $ \conn -> do
        Sqlite.execute_ conn "PRAGMA busy_timeout = 2000"
        either (const Nothing) (Just . Db.runStatus) <$> Db.getRunById conn rid
    pure $ either (\(_ :: Sqlite.SQLError) -> Nothing) id r
  where
    openDb = do
        fp <- maybe (fail "HH200_SQLITE unset") pure =<< lookupEnv "HH200_SQLITE"
        Sqlite.open fp
