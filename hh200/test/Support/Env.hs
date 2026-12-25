{-# LANGUAGE OverloadedStrings #-}

-- | Temporary files, environment variables and stderr: everything a test
-- borrows from the machine, given back when the test ends.
--
-- hh200 reads its database path, control socket and script root from the
-- environment, which the whole process shares; "Spec" runs one test at a time.
module Support.Env
  ( withTempDir
  , withTempFile
  , withEnvVar
  , withoutEnvVar
  , withTestDb
  , withScript
  , withSocketPath
  , withStderrCaptured
  ) where

import           Control.Exception (bracket, bracket_, finally)
import           Control.Monad (when)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TE
import qualified Data.ByteString as BS
import qualified Database.SQLite.Simple as Sqlite
import           GHC.IO.Handle (hDuplicate, hDuplicateTo)
import           System.Directory (createDirectory, getTemporaryDirectory, removeDirectoryRecursive, removeFile)
import           System.Environment (lookupEnv, setEnv, unsetEnv)
import           System.FilePath ((</>))
import           System.IO (BufferMode (..), IOMode (..), hClose, hFlush, hSetBuffering, openTempFile, stderr, withFile)

import           Hh200.Database (initDb)

-- | An empty directory.
withTempDir :: (FilePath -> IO a) -> IO a
withTempDir = bracket create removeDirectoryRecursive
  where
    create = do
        tmp <- getTemporaryDirectory
        (path, h) <- openTempFile tmp "hh200-test"
        hClose h >> removeFile path >> createDirectory path
        pure path

-- | A file with this name and content (written as UTF-8), alone in its directory.
withTempFile :: FilePath -> String -> (FilePath -> IO a) -> IO a
withTempFile name content act = withTempDir $ \dir -> do
    BS.writeFile (dir </> name) (TE.encodeUtf8 (Text.pack content))
    act (dir </> name)

withEnvVar :: String -> String -> IO a -> IO a
withEnvVar name value act = restoring name (setEnv name value >> act)

withoutEnvVar :: String -> IO a -> IO a
withoutEnvVar name act = restoring name (unsetEnv name >> act)

restoring :: String -> IO a -> IO a
restoring name act = do
    before <- lookupEnv name
    act `finally` maybe (unsetEnv name) (setEnv name) before

-- | Point @HH200_SQLITE@ at a fresh database with the schema the binary makes
-- ('initDb'). With 'True', it holds one running run and one of its requests.
withTestDb :: Bool -> IO a -> IO a
withTestDb seeded act = withTempDir $ \dir -> withEnvVar "HH200_SQLITE" (dir </> "hh200.sqlite") $ do
    conn <- initDb
    when seeded (seed conn)
    Sqlite.close conn
    act

seed :: Sqlite.Connection -> IO ()
seed conn = do
    Sqlite.execute conn
        "INSERT INTO runs (name, script_path, started_at, ended_at, status, concurrency, rate_limit, control_socket) \
        \VALUES (?, ?, ?, ?, ?, ?, ?, ?)"
        ( "my run" :: String
        , "/tmp/x.hhs" :: String
        , 1234567890 :: Int
        , Nothing :: Maybe Int
        , "running" :: String
        , 5 :: Int
        , 10.5 :: Double
        , "/tmp/cs" :: String
        )
    Sqlite.execute conn
        "INSERT INTO requests (run_id, seq, sent_at, duration_ms, method, url, status_code, error, bytes_in, bytes_out, worker_id) \
        \VALUES (1, 0, 1234567890, 12.5, 'GET', 'http://example.com/x', 200, NULL, 100, 50, 0)"
        ()
    Sqlite.execute conn
        "INSERT INTO request_headers (request_id, direction, name, value) \
        \VALUES (1, 'response', 'Content-Type', 'text/plain')"
        ()
    Sqlite.execute conn
        "INSERT INTO request_bodies (request_id, direction, content, truncated) \
        \VALUES (1, 'response', X'68656C6C6F', 0)"
        ()

-- | A script file, with @HH200_SCRIPT_ROOT@ pointing at its directory.
withScript :: String -> (FilePath -> IO a) -> IO a
withScript content act = do
    tmp <- getTemporaryDirectory
    -- The root is the shared temp directory, so that a second script opened
    -- inside the first is still under it.
    withTempFile "script.hhs" content $ \path -> withEnvVar "HH200_SCRIPT_ROOT" tmp (act path)

-- | Point @HH200_CONTROL_SOCKET@ at a path nothing uses yet.
withSocketPath :: (FilePath -> IO a) -> IO a
withSocketPath act = withTempDir $ \dir ->
    let path = dir </> "control.sock" in withEnvVar "HH200_CONTROL_SOCKET" path (act path)

-- | What the action returns, and what it wrote to stderr.
withStderrCaptured :: IO a -> IO (a, String)
withStderrCaptured act = withTempDir $ \dir -> do
    let path = dir </> "stderr"
    r <- withFile path WriteMode $ \fh -> bracket (hDuplicate stderr) hClose $ \saved ->
        -- As in the binary: the duplicate would take the file's block buffering.
        bracket_ (hDuplicateTo fh stderr >> hSetBuffering stderr NoBuffering)
                 (hFlush stderr >> hDuplicateTo saved stderr)
                 act
    err <- readFile path
    length err `seq` pure (r, err)
