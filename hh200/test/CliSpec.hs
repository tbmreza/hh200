{-# LANGUAGE OverloadedStrings #-}

-- | CLI paths that used to crash on an @undefined@ stub: they exit with a
-- status now.
module CliSpec (spec) where

import           Control.Exception (finally, try)
import           System.Directory (doesFileExist, getTemporaryDirectory, removeDirectoryRecursive, createDirectory, removeFile)
import           System.Environment (setEnv, unsetEnv)
import           System.Exit (ExitCode (..))
import           System.FilePath ((</>))
import           System.IO (hClose, openTempFile)
import           Test.Tasty
import           Test.Tasty.HUnit

import           Hh200.Cli (AnalyzeOptions (..), Args (..), MainThread (..), OutputFormat (..), go, mkArgs)

spec :: TestTree
spec = testGroup "CLI"
    [ testCase "generate with no run to report writes an empty file and exits 1" $
        withTempDir $ \dir -> do
            let out = dir </> "report.json"
            setEnv "HH200_SQLITE" (dir </> "hh200.sqlite")
            r <- try (go mkArgs { mode = Generate { generateOut = Just out } })
                `finally` unsetEnv "HH200_SQLITE"
            assertEqual "exit status" (Left (ExitFailure 1)) r
            assertBool "output file created" =<< doesFileExist out

    , testCase "analyze with a source says it isn't implemented and exits 1" $ do
        r <- try (go mkArgs { mode = Analyze (AnalyzeOptions (Just "flow.hhs") FmtText Nothing) })
        assertEqual "exit status" (Left (ExitFailure 1)) r
    ]

withTempDir :: (FilePath -> IO a) -> IO a
withTempDir k = do
    tmp <- getTemporaryDirectory
    (marker, h) <- openTempFile tmp "hh200-cli"
    hClose h
    removeFile marker
    createDirectory marker
    k marker `finally` removeDirectoryRecursive marker
